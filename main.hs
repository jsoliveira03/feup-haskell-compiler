import Data.List (intercalate)
import Data.List (sortOn)
import Data.List (isPrefixOf)
import Debug.Trace

import Data.Char
import Control.Monad (forM_)

data Inst =
  Push Integer | Add | Mult | Sub | Tru | Fals | Equ | Le | And | Neg | Fetch String | Store String | Noop |
  Branch Code Code | Loop Code Code
  deriving Show
type Code = [Inst]

data StackValue = IntVal Integer | BoolVal String
  deriving Show

type Stack = [StackValue]
instance Eq StackValue where
    IntVal x == IntVal y = x == y
    BoolVal x == BoolVal y = x == y
    _ == _ = False

type State = [(String, StackValue)]


createEmptyStack :: Stack
createEmptyStack = []

boolToString :: Bool -> String
boolToString True = "tt"
boolToString False = "ff"

-- Function to convert StackValue to String
stackValueToString :: StackValue -> String
stackValueToString (IntVal n) = show n
stackValueToString (BoolVal "tt") = "True"
stackValueToString (BoolVal "ff") = "False"
stackValueToString _ = "Unknown Value"

-- stack2Str function
stack2Str :: Stack -> String
stack2Str stack = intercalate "," $ map stackValueToString stack

createEmptyState :: State
createEmptyState = []

-- Helper function to convert a state pair to a string
statePairToString :: (String, StackValue) -> String
statePairToString (var, IntVal n) = var ++ "=" ++ show n
statePairToString (var, BoolVal "tt") = var ++ "=True"
statePairToString (var, BoolVal "ff") = var ++ "=False"

-- state2Str function
state2Str :: State -> String
state2Str state = intercalate "," . map statePairToString . sortOn fst $ state

run :: (Code, Stack, State) -> (Code, Stack, State)
run ([], stk, st) = ([], stk, st)
run (inst:restCode, stk, st) = 
    case inst of
    Push n -> run (restCode, IntVal n : stk, st)
    Add    -> case stk of
        (IntVal x:IntVal y:rest) -> run (restCode, IntVal (x + y) : rest, st)
        _ -> error "Arithmetic operation error"
    Mult   -> case stk of
        (IntVal x:IntVal y:rest) -> run (restCode, IntVal (x * y) : rest, st)
        _ -> error "Arithmetic operation error"
    Sub    -> case stk of
        (IntVal x:IntVal y:rest) -> run (restCode, IntVal (x - y) : rest, st)
        _ -> error "Arithmetic operation error"
    Tru -> run (restCode, BoolVal "tt" : stk, st)
    Fals -> run (restCode, BoolVal "ff" : stk, st)
    Equ    -> case stk of
        (v1:v2:rest) -> run (restCode, BoolVal (boolToString (v1 == v2)) : rest, st)
        _ -> error "Equality operation error"
    Le -> case stk of
        (IntVal x:IntVal y:rest) -> run (restCode, BoolVal (boolToString (x <= y)) : rest, st)
        _ -> error "Le: Stack underflow or type error"
    And -> case stk of
        (BoolVal x:BoolVal y:rest) -> run (restCode, BoolVal (show $ x == "tt" && y == "tt") : rest, st)
        _ -> error "And: Stack underflow or type error"
    Neg -> case stk of
        (BoolVal x:rest) -> run (restCode, BoolVal (if x == "tt" then "ff" else "tt") : rest, st)
        _ -> error "Neg: Stack underflow or type error"
    Fetch x -> case lookup x st of
        Just val -> run (restCode, val : stk, st)
        Nothing -> error $ "Fetch: Variable " ++ x ++ " not found"
    Store x -> case stk of
        (val:rest) -> run (restCode, rest, (x, val) : filter ((/= x) . fst) st)
        _ -> error "Store: Stack underflow"
    Branch c1 c2 -> case stk of
        (BoolVal x:rest) -> run ((if x == "tt" then c1 else c2) ++ restCode, rest, st)
        _ -> error "Branch: Stack underflow or type error"
    Loop c1 c2 -> run (c1 ++ [Branch (c2 ++ [Loop c1 c2]) [Noop]] ++ restCode, stk, st)
    Noop -> run (restCode, stk, st)

-- To help you test your assembler
testAssembler :: Code -> (String, String)
testAssembler code = (stack2Str stack, state2Str state)
  where (_,stack,state) = run(code, createEmptyStack, createEmptyState)




-- print $ testAssembler [Push 10,Push 4,Push 3,Sub,Mult] == ("-10","") --correct
-- print $ testAssembler [Fals,Push 3,Tru,Store "var",Store "a", Store "someVar"] == ("","a=3,someVar=False,var=True") --correct
-- print $ testAssembler [Fals,Store "var",Fetch "var"] == ("False","var=False") --correct
-- print $ testAssembler [Push (-20),Tru,Fals] == ("False,True,-20","") --correct
-- print $ testAssembler [Push (-20),Tru,Tru,Neg] == ("False,True,-20","") --correct
-- print $ testAssembler [Push (-20),Tru,Tru,Neg,Equ] == ("False,-20","") --correct
-- print $ testAssembler [Push (-20),Push (-21), Le] == ("True","") --correct
-- print $ testAssembler [Push 5,Store "x",Push 1,Fetch "x",Sub,Store "x"] == ("","x=4") --correct
-- print $ testAssembler [Tru, Branch [Push 1, Push 4] [Push 2], Push 3] == ("3,4,1","") --correct
-- print $ testAssembler [Push 10,Store "i",Push 1,Store "fact",Loop [Push 1,Fetch "i",Equ,Neg] [Fetch "i",Fetch "fact",Mult,Store "fact",Push 1,Fetch "i",Sub,Store "i"]] == ("","fact=3628800,i=1") --correct


-- Part 2

data Aexp = Var String         -- Variable
          | IntConst Integer   -- Integer constant
          | AAdd Aexp Aexp     -- Addition
          | ASub Aexp Aexp     -- Subtraction
          | AMul Aexp Aexp     -- Multiplication
  deriving (Show, Eq)

data Bexp = BTrue             -- Boolean constant true
          | BFalse             -- Boolean constant false
          | BEq Aexp Aexp      -- Equality
          | BLe Aexp Aexp      -- Less than or equal to
          | BNot Bexp          -- Logical NOT
          | BAnd Bexp Bexp     -- Logical AND
          | BOr Bexp Bexp      -- Logical OR
  deriving (Show, Eq)

data Stm = Assign String Aexp      -- Assignment
         | Seq [Stm]              -- Sequence of statements
         | If Bexp Stm Stm        -- If statement
         | While Bexp Stm         -- While loop
  deriving (Show, Eq)

type Program = [Stm]

-- compA :: Aexp -> Code
compA :: Aexp -> Code
compA (Var x) = [Fetch x]
compA (IntConst n) = [Push n]
compA (AAdd a1 a2) = compA a1 ++ compA a2 ++ [Add]
compA (ASub a1 a2) = compA a1 ++ compA a2 ++ [Sub]
compA (AMul a1 a2) = compA a1 ++ compA a2 ++ [Mult]

-- compB :: Bexp -> Code
compB :: Bexp -> Code
compB BTrue = [Tru]
compB BFalse = [Fals]
compB (BEq a1 a2) = compA a1 ++ compA a2 ++ [Equ]
compB (BLe a1 a2) = compA a1 ++ compA a2 ++ [Le]
compB (BNot b) = compB b ++ [Neg]
compB (BAnd b1 b2) = compB b1 ++ compB b2 ++ [And]


-- compile :: Program -> Code
compile :: [Stm] -> Code
compile [] = []
compile (s:rest) = case s of
    Assign x a -> compA a ++ [Store x]
    Seq ss -> compile ss  
    If b s1 s2 -> compB b ++ [Branch (compile [s1]) (compile [s2])]
    While b s -> [Loop (compB b ++ [Neg]) (compile [s])]

myLexer :: String -> [[String]]
myLexer s = case break (== ';') s of
    (left, ';':right) -> if null (words left) then myLexer right else words left : myLexer right
    (left, _) -> if null (words left) then [] else [words left]

parseStm :: [String] -> Stm
parseStm (x : ":=" : ys) = Assign x (parseAexp ys)
parseStm ("if" : rest ) = 
    let (condition, trueBranch, falseBranch) = parseIf rest
    in If (parseBexp condition) (parseStm trueBranch) (parseStm falseBranch)
parseStm xs = error $ "Invalid statement: " ++ unwords xs

parseIf :: [String] -> ([String], [String], [String])
parseIf xs = let (condition, rest) = parseCondition xs
                 (trueBranch, falseBranch) = parseBranch rest
             in (condition, trueBranch, falseBranch)

parseCondition :: [String] -> ([String], [String])
parseCondition xs = let (condition, rest) = break (== "then") xs
                    in (condition, tail rest)

parseBranch :: [String] -> ([String], [String])
parseBranch xs = let (trueBranch, rest) = break (== "else") xs
                 in (trueBranch, tail rest)

parseAexp :: [String] -> Aexp
parseAexp [x, "+", y] = AAdd (parseAexp [x]) (parseAexp [y])
parseAexp [x, "-", y] = ASub (parseAexp [x]) (parseAexp [y])
parseAexp [x, "*", y] = AMul (parseAexp [x]) (parseAexp [y])
parseAexp [x] = if all isDigit x then IntConst (read x) else Var x
parseAexp _ = error "Invalid expression"

parseBexp :: [String] -> Bexp
parseBexp ["not", x] = BNot (parseBexp [x])
parseBexp (x : "==" : y : xs) = BEq (parseAexp [x]) (parseAexp [y])
parseBexp (x : "<=" : y : xs) = BLe (parseAexp [x]) (parseAexp [y])
parseBexp (x : "and" : y : xs) = BAnd (parseBexp [x]) (parseBexp [y])
parseBexp ["True"] = BTrue
parseBexp ["False"] = BFalse
parseBexp xs = error $ "Invalid bool expression: " ++ unwords xs

parse :: String -> Program
parse = map parseStm . myLexer


-- To help you test your parser
testParser :: String -> (String, String)
testParser programCode = (stack2Str stack, state2Str state)
  where (_,stack,state) = run(compile (parse programCode), createEmptyStack, createEmptyState)

{- main :: IO()
main = do
  print $ testParser "x := 5; x := x - 1;" == ("","x=4")
  --print $ testParser "if (not True and 2 <= 5 = 3 == 4) then x :=1 else y := 2" == ("","y=2")
  print $ testParser "x := 42; if x <= 43 then x := 1; else (x := 33; x := x+1;)" == ("","x=1")
  print $ testParser "x := 42; if x <= 43 then x := 1; else x := 33; x := x+1;" == ("","x=2")
  print $ testParser "x := 42; if x <= 43 then x := 1; else x := 33; x := x+1; z := x+x;" == ("","x=2,z=4")
  print $ testParser "x := 2; y := (x - 3)*(4 + 2*3); z := x +x*(2);" == ("","x=2,y=-10,z=6")
  print $ testParser "i := 10; fact := 1; while (not(i == 1)) do (fact := fact * i; i := i - 1;);" == ("","fact=3628800,i=1")
 -}

main :: IO()
main = do
  let testCases = [ "x := 5; x := x - 1;"
                  , "x := 42; if x <= 43 then x := 1; else (x := 33; x := x+1;)"
                  , "x := 42; if x <= 43 then x := 1; else x := 33; x := x+1;"
                  , "x := 42; if x <= 43 then x := 1; else x := 33; x := x+1; z := x+x;"
                  , "x := 2; y := (x - 3)*(4 + 2*3); z := x +x*(2);"
                  , "i := 10; fact := 1; while (not(i == 1)) do (fact := fact * i; i := i - 1;);"
                  ]

  forM_ testCases $ \testCase -> do
    putStrLn $ "Testing: " ++ testCase
    print $ testParser testCase
    putStrLn ""