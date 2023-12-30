import Data.List (intercalate)
import Data.List (sortOn)
import Data.List (isPrefixOf)
import Data.List (elemIndex)
import Debug.Trace
import Text.Read (readMaybe)
import Data.Char
import Control.Monad (forM_)
import Control.DeepSeq (deepseq)
import Data.List (sortBy)
import Data.Ord (comparing)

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
statePairToString (var, val) = var ++ "=" ++ show val

-- state2Str function
state2Str :: State -> String
state2Str state = intercalate "," . map statePairToString . sortOn fst $ state

run :: (Code, Stack, State) -> (Code, Stack, State)
run ([], stk, st) = 
    let finalDebugInfo = "Final State: Stack: " ++ show stk ++ ", State: " ++ show st
    in trace finalDebugInfo ([], stk, st)
run (inst:restCode, stk, st) = 
    let debugInfo = "Executing: " ++ show inst 
                    ++ ", Stack: " ++ show stk 
                    ++ ", State: " ++ show st
    in trace debugInfo $
       case inst of
            Push n -> run (restCode, IntVal n : stk, st)
            Add    -> case stk of
                (IntVal x:IntVal y:rest) -> run (restCode, IntVal (x + y) : rest, st)
                _ -> error "Arithmetic operation error"
            Mult   -> case stk of
                (IntVal x:IntVal y:rest) -> run (restCode, IntVal (x * y) : rest, st)
                _ -> error "Arithmetic operation error"
            Sub    -> case stk of
                (IntVal x:IntVal y:rest) -> run (restCode, IntVal (y - x) : rest, st)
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
                (BoolVal x:BoolVal y:rest) -> run (restCode, BoolVal (if x == "tt" && y == "tt" then "tt" else "ff") : rest, st)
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
          | BBoolEq Bexp Bexp  -- Boolean Equality
          | BLe Aexp Aexp      -- Less than or equal to
          | BNot Bexp          -- Logical NOT
          | BAnd Bexp Bexp     -- Logical AND
          | BOr Bexp Bexp      -- Logical OR
  deriving (Show, Eq)

data Stm = Assign String Aexp      -- Assignment
         | Seq [Stm]              -- Sequence of statements
         | If Bexp Stm Stm        -- If statement
         | While Bexp [Stm]         -- While loop
         | SBranch Bexp [Stm] [Stm] 
  deriving (Show, Eq)

-- Token definitions
data Token = Keyword String | Operator String | Symbol String | Identifier String | Number String deriving Show

instance Eq Token where
    Keyword a == Keyword b = a == b
    Operator a == Operator b = a == b
    Identifier a == Identifier b = a == b
    Number a == Number b = a == b
    _ == _ = False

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
compB (BBoolEq b1 b2) = compB b1 ++ compB b2 ++ [Equ]
compB (BLe a1 a2) = compA a1 ++ compA a2 ++ [Le]
compB (BNot b) = compB b ++ [Neg]
compB (BAnd b1 b2) = compB b1 ++ compB b2 ++ [And]


-- compile :: Program -> Code
compile :: [Stm] -> Code
compile program = 
    let compiledCode = compile' program
    in trace ("Compiled code: " ++ show compiledCode) compiledCode

compile' :: [Stm] -> Code
compile' [] = []
compile' (s:rest) = case s of
    Assign x a -> compA a ++ [Store x] ++ compile' rest
    Seq ss -> compile' ss ++ compile' rest
    SBranch bexp stm1 stm2  -> compB bexp ++ [Branch (compile' stm1) (compile' stm2)] ++ compile' rest
    If b s1 s2 -> compB b ++ [Branch (compile' [s1]) (compile' [s2])] ++ compile' rest
    While b s -> [Loop (compB b) (compile' s)] ++ compile' rest

-- List of keywords
keywords :: [String]
keywords = ["if", "then", "else", "while", "do", "not", "and"]

-- List of operators
operators :: [String]
operators = ["+", "-", "*", "/", "=", "==", "<=", ":="]

-- Updated lexer function to return [String]
lexer :: String -> [String]
lexer [] = []
lexer str@(c:cs)
    | isSpace c = lexer cs
    | isAlpha c = let (word, rest) = span isAlphaNum str in word : lexer rest
    | isDigit c = let (num, rest) = span isDigit str in num : lexer rest
    | otherwise = lexerSymbol str

-- Updated lexerSymbol function to return [String]
lexerSymbol :: String -> [String]
lexerSymbol [] = []
lexerSymbol str = case findMatch str operators of
    Just op -> op : lexer (drop (length op) str)
    Nothing -> [head str] : lexer (tail str)

-- Helper function to find the longest matching operator
findMatch :: String -> [String] -> Maybe String
findMatch str ops = foldr (\op acc -> if op `isPrefixOf` str then Just op else acc) Nothing ops


-- Convert a Token to its string representation
tokenToString :: Token -> String
tokenToString (Keyword kw) = kw
tokenToString (Operator op) = op
tokenToString (Symbol sym) = sym
tokenToString (Identifier id) = id
tokenToString (Number num) = num

-- Debugging function for the lexer
debugLexer :: String -> [String]
debugLexer input = let tokens = lexer input
                   in traceShow tokens tokens

parseaux :: [String] -> [Stm] -> [Stm]
parseaux [] stm = stm
parseaux (a:":=":rest) stm = 
    case elemIndex ";" (a:":=":rest) of
        Just x -> case parseSumOrProdOrIntOrPar (drop 2 (take x (a:":=":rest))) of
            Just (expr,[]) -> parseaux (drop (x + 1) (a:":=":rest)) (stm ++ [Assign a expr])
            Nothing -> error "Parse Error"
            _ -> error "Parse Error"
        Nothing -> error "Missing semicolon"
parseaux ("(":rest) stm = 
    case elemIndex ")" ("(":rest) of
        Just x -> parseaux (drop (x + 1) ("(":rest)) (stm ++ parseaux (drop 1 (take x ("(":rest))) [])
        Nothing -> error "Unmatched parenthesis"
parseaux (";":rest) stm = parseaux rest stm
parseaux ("if":rest) stm = let thenpos = (getjustvalue (elemIndex "then" ("if":rest)))
                               elsepos = (getjustvalue (elemIndex "else" ("if":rest)))
                               arrayafter = (drop (elsepos) ("if":rest))
                            in case takefirstelement arrayafter of
                              "(" -> parseaux (drop (getjustvalue (elemIndex ")" arrayafter)) arrayafter) (stm++[SBranch (getJustvalueBexp ((parseAndandBoolEq (checkifPar (drop 1 (take (thenpos-1) ("if":rest))))))) (parseaux (drop thenpos (take (elsepos-1) ("if":rest))) []) (parseaux (take (getjustvalue (elemIndex ")" arrayafter)) arrayafter ) [] )])
                              _  -> parseaux (drop (getjustvalue (elemIndex ";" arrayafter)) arrayafter) (stm++[SBranch (getJustvalueBexp ((parseAndandBoolEq (checkifPar (drop 1 (take (thenpos-1) ("if":rest))))))) (parseaux (drop thenpos (take (elsepos-1) ("if":rest))) []) (parseaux (take (getjustvalue (elemIndex ";" arrayafter)) arrayafter ) [] )])
parseaux ("while":rest) stm = let dopos = (getjustvalue (elemIndex "do" ("while":rest)))
                                  arrayafter = (drop (dopos) ("while":rest))
                              in case takefirstelement arrayafter of
                                "(" -> parseaux (drop (getjustvalue (elemIndex ")" arrayafter)) arrayafter) (stm++[While (getJustvalueBexp ((parseAndandBoolEq (checkifPar (drop 1 (take (dopos-1) ("while":rest))))))) (parseaux (take (getjustvalue (elemIndex ")" arrayafter)) arrayafter ) [] )])
                                _ -> parseaux (drop (getjustvalue (elemIndex ";" arrayafter)) arrayafter) (stm++[While (getJustvalueBexp ((parseAndandBoolEq (checkifPar (drop 1 (take (dopos-1) ("while":rest))))))) (parseaux (take (getjustvalue (elemIndex ";" arrayafter)) arrayafter ) [] )])

getJustvalueBexp :: Maybe (Bexp,[String]) -> Bexp
getJustvalueBexp (Just (a,[")"])) = a
getJustvalueBexp (Just (a,[])) = a
getJustvalueBexp Nothing = error "Parse Error"

checkifPar :: [String] -> [String]
checkifPar ("(":rest) = drop 1 (take (length ("(":rest)) ("(":rest))
checkifPar rest = rest

takefirstelement :: [String] -> String
takefirstelement ("(":rest) = "("
takefirstelement (a:rest) = a

parseInt :: [String] -> Maybe (Aexp, [String])
parseInt (numStr : rest) =
    case readMaybe numStr of
        Just num -> Just (IntConst num, rest)
        Nothing  -> Nothing
parseInt _ = Nothing

parseProdOrInt :: [String] -> Maybe (Aexp, [String])
parseProdOrInt tokens =
    case parseInt tokens of
        Just (expr1, "*" : restTokens) ->
            case parseProdOrInt restTokens of
                Just (expr2, remainingTokens) -> Just (AMul expr1 expr2, remainingTokens)
                Nothing -> Nothing
        result -> result

parseSumOrProdOrInt :: [String] -> Maybe (Aexp, [String])
parseSumOrProdOrInt tokens =
    case parseProdOrInt tokens of
        Just (expr1, "+" : restTokens) ->
            case parseSumOrProdOrInt restTokens of
                Just (expr2, remainingTokens) -> Just (AAdd expr1 expr2, remainingTokens)
                Nothing -> Nothing
        Just (expr1, "-" : restTokens) ->
            case parseSumOrProdOrInt restTokens of
                Just (expr2, remainingTokens) -> Just (ASub expr1 expr2, remainingTokens)
                Nothing -> Nothing
        result -> result

parseIntOrParentExpr :: [String] -> Maybe (Aexp, [String])
parseIntOrParentExpr tokens = case tokens of
    "(" : rest ->
        case parseSumOrProdOrIntOrPar rest of
            Just (expression, ")" : remainingTokens) -> Just (expression, remainingTokens)
            _ -> Nothing
    token : remainingTokens ->
        case readMaybe token :: Maybe Integer of
            Just num -> Just (IntConst num, remainingTokens)
            Nothing  -> Just (Var token, remainingTokens)
    [] -> Nothing

parseProdOrIntOrPar :: [String] -> Maybe (Aexp, [String])
parseProdOrIntOrPar tokens =
    case parseIntOrParentExpr tokens of
        Just (expr1, "*" : restTokens) ->
            case parseProdOrIntOrPar restTokens of
                Just (expr2, remainingTokens) -> Just (AMul expr1 expr2, remainingTokens)
                Nothing -> Nothing
        result -> result

parseSumOrProdOrIntOrPar :: [String] -> Maybe (Aexp, [String])
parseSumOrProdOrIntOrPar tokens =
    case parseProdOrIntOrPar tokens of
        Just (expr1, "+" : restTokens) ->
            case parseSumOrProdOrIntOrPar restTokens of
                Just (expr2, remaining) -> Just (AAdd expr1 expr2, remaining)
                Nothing -> Nothing
        Just (expr1, "-" : restTokens) ->
            case parseSumOrProdOrIntOrPar restTokens of
                Just (expr2, remaining) -> Just (ASub expr1 expr2, remaining)
                Nothing -> Nothing
        result -> result

parseLessOrEqOrTrueOrFalseOrParentOrArith :: [String] -> Maybe (Bexp,[String])
parseLessOrEqOrTrueOrFalseOrParentOrArith ("(":rest) =
  case parseAndandBoolEq rest of
    Just (expr,(")":restString1)) -> Just (expr,restString1)
    Just _ -> Nothing
    Nothing -> Nothing
parseLessOrEqOrTrueOrFalseOrParentOrArith ("True":rest) = Just (BTrue,rest)
parseLessOrEqOrTrueOrFalseOrParentOrArith ("False":rest) = Just (BFalse,rest)
parseLessOrEqOrTrueOrFalseOrParentOrArith rest =
  case parseSumOrProdOrIntOrPar rest of
    Just (expr1,("<=":restString1)) ->
      case parseSumOrProdOrIntOrPar restString1 of
        Just (expr2,restString2) ->
          Just (BLe expr2 expr1, restString2)
        Nothing -> Nothing
    Just (expr1,("==":restString1)) ->
      case parseSumOrProdOrIntOrPar restString1 of
        Just (expr2,restString2) ->
          Just (BEq expr1 expr2, restString2)
        Nothing -> Nothing
    result -> Nothing

parseNegAndLessAndEq :: [String] -> Maybe(Bexp, [String])
parseNegAndLessAndEq ("not":rest) =
    case parseLessOrEqOrTrueOrFalseOrParentOrArith rest of
      Just (expr1,restString1) ->
        Just (BNot expr1,restString1)
      result -> result
parseNegAndLessAndEq rest = parseLessOrEqOrTrueOrFalseOrParentOrArith rest

parseBoolEqAndNeg :: [String] -> Maybe(Bexp, [String])
parseBoolEqAndNeg rest =
  case parseNegAndLessAndEq rest of
    Just (expr1, ("=":restString1)) ->
      case parseBoolEqAndNeg restString1 of
        Just (expr2, restString2) ->
          Just (BBoolEq expr1 expr2, restString2)
        Nothing -> Nothing
    result -> result

parseAndandBoolEq :: [String] -> Maybe(Bexp,[String])
parseAndandBoolEq rest =
  case parseBoolEqAndNeg rest of
    Just (expr1, ("and":restString1)) ->
      case parseAndandBoolEq restString1 of
        Just (expr2, restString2) ->
          Just (BAnd expr1 expr2, restString2)
        Nothing -> Nothing
    result -> result

getjustvalue :: Num a => Maybe a -> a
getjustvalue (Just a) = a+1

parse :: String -> [Stm]
parse str = parseaux (debugLexer str) []

-- To help you test your parser
testParser :: String -> (String, String)
testParser programCode = (stack2Str stack, state2Str state)
  where (_,stack,state) = run(compile (parse programCode), createEmptyStack, createEmptyState)

main :: IO()
main = do
  print $ testParser "x := 5; x := x - 1;" == ("","x=4") -- correct
  print $ testParser "x := 0 - 2;" == ("","x=-2") --correct
  -- print $ testParser "if (not True and 2 <= 5 = 3 == 4) then x :=1; else y := 2;" == ("","y=2")
  -- print $ testParser "if (not True and 2 <= 5 = 3 == 4) then x :=1 else y := 2" == ("","y=2") --later
  -- print $ testParser "x := 42; if x <= 43 then x := 1; else (x := 33; x := x+1;)" == ("","x=1")
  -- print $ testParser "x := 42; if x <= 43 then x := 1; else x := 33; x := x+1;" == ("","x=2")
  -- print $ testParser "x := 42; if x <= 43 then x := 1; else x := 33; x := x+1; z := x+x;" == ("","x=2,z=4")
  -- print $ testParser "x := 2; y := (x - 3)*(4 + 2*3); z := x +x*(2);" == ("","x=2,y=-10,z=6")
  -- print $ testParser "i := 10; fact := 1; while (not(i == 1)) do (fact := fact * i; i := i - 1;);" == ("","fact=3628800,i=1")
 

