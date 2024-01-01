import Data.List (intercalate, sortOn, isPrefixOf, elemIndex, sortBy)
import Data.Ord (comparing)
import Debug.Trace
import Text.Read (readMaybe)
import Data.Char
import Control.Monad (forM_)
import Control.DeepSeq (deepseq)
import Data.Maybe (fromMaybe)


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

stackValueToString :: StackValue -> String
stackValueToString (IntVal n) = show n
stackValueToString (BoolVal "tt") = "True"
stackValueToString (BoolVal "ff") = "False"
stackValueToString _ = "Unknown Value"

stack2Str :: Stack -> String
stack2Str stack = intercalate "," $ map stackValueToString stack

createEmptyState :: State
createEmptyState = []

statePairToString :: (String, StackValue) -> String
statePairToString (var, IntVal n) = var ++ "=" ++ show n
statePairToString (var, BoolVal "tt") = var ++ "=True"
statePairToString (var, BoolVal "ff") = var ++ "=False"
statePairToString (var, val) = var ++ "=" ++ show val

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

data Aexp = Var String        
          | IntConst Integer   
          | AAdd Aexp Aexp     
          | ASub Aexp Aexp     
          | AMul Aexp Aexp     
  deriving (Show, Eq)

data Bexp = BTru             
          | BFals            
          | BEq Aexp Aexp      
          | BBoolEq Bexp Bexp 
          | BLe Aexp Aexp      
          | BNot Bexp         
          | BAnd Bexp Bexp     
          | BOr Bexp Bexp      
  deriving (Show, Eq)

data Stm = Assign String Aexp      
         | Seq [Stm]              
         | If Bexp Stm Stm        
         | While Bexp [Stm]         
         | SBranch Bexp [Stm] [Stm] 
  deriving (Show, Eq)

data Token = Keyword String | Operator String | Symbol String | Identifier String | Number String deriving Show

instance Eq Token where
    Keyword a == Keyword b = a == b
    Operator a == Operator b = a == b
    Identifier a == Identifier b = a == b
    Number a == Number b = a == b
    _ == _ = False

type Program = [Stm]

compA :: Aexp -> Code
compA (Var x) = [Fetch x]
compA (IntConst n) = [Push n]
compA (AAdd a1 a2) = compA a1 ++ compA a2 ++ [Add]
compA (ASub a1 a2) = compA a2 ++ compA a1 ++ [Sub]
compA (AMul a1 a2) = compA a1 ++ compA a2 ++ [Mult]

compB :: Bexp -> Code
compB BTru = [Tru]
compB BFals = [Fals]
compB (BEq a1 a2) = compA a1 ++ compA a2 ++ [Equ]
compB (BBoolEq b1 b2) = compB b1 ++ compB b2 ++ [Equ]
compB (BLe a1 a2) = compA a2 ++ compA a1 ++ [Le]
compB (BNot b) = compB b ++ [Neg]
compB (BAnd b1 b2) = compB b1 ++ compB b2 ++ [And]


compile:: [Stm] -> Code
compile[] = []
compile(s:rest) = case s of
    Assign x a -> compA a ++ [Store x] ++ compile rest
    Seq ss -> compile ss ++ compile rest
    SBranch bexp stm1 stm2  -> compB bexp ++ [Branch (compile stm1) (compile stm2)] ++ compile rest
    If b s1 s2 -> compB b ++ [Branch (compile [s1]) (compile [s2])] ++ compile rest
    While b s -> [Loop (compB b) (compile s)] ++ compile rest

keywords :: [String]
keywords = ["if", "then", "else", "while", "do", "not", "and"]

operators :: [String]
operators = ["==", ":=", "<=", "+", "-", "*", "/", "="]

lexer :: String -> [String]
lexer [] = []
lexer str@(c:cs)
    | isSpace c = lexer cs
    | isAlpha c = let (word, rest) = span isAlphaNum str in word : lexer rest
    | isDigit c = let (num, rest) = span isDigit str in num : lexer rest
    | otherwise = lexerSymbol str

lexerSymbol :: String -> [String]
lexerSymbol [] = []
lexerSymbol str = case findMatch str operators of
    Just op -> op : lexer (drop (length op) str)
    Nothing -> [head str] : lexer (tail str)

findMatch :: String -> [String] -> Maybe String
findMatch str ops = foldr (\op acc -> if op `isPrefixOf` str then Just op else acc) Nothing ops


tokenToString :: Token -> String
tokenToString (Keyword kw) = kw
tokenToString (Operator op) = op
tokenToString (Symbol sym) = sym
tokenToString (Identifier id) = id
tokenToString (Number num) = num


parseStm :: [String] -> [Stm] -> [Stm]
parseStm [] statements = statements
parseStm (word:":=":rest) statements =
    let (exprTokens, remainingTokens) = break (== ";") rest
    in case parseArithmeticExpressions exprTokens of
        Just (expression, []) -> parseStm remainingTokens (statements ++ [Assign word expression])
        _ -> error "Syntax Error"
parseStm ("(":tokens) statements = 
    let (innerTokens, remainingTokens) = span (/= ")") tokens
    in if null remainingTokens 
       then error "Parenthesis mismatch"
       else parseStm (tail remainingTokens) (statements ++ parseStm innerTokens [])
parseStm (";":tokens) statements = parseStm tokens statements
parseStm ("if":tokens) statements = 
    let thenIndex = incrementJust (elemIndex "then" ("if":tokens))
        elseIndex = incrementJust (elemIndex "else" ("if":tokens))
        postElseTokens = drop elseIndex ("if":tokens)
    in case extractFirstToken postElseTokens of
        "(" -> parseStm (drop (incrementJust (elemIndex ")" postElseTokens)) postElseTokens) (statements ++ [SBranch (extractBoolExpr (parseLogicalAnd (removeOpeningParen (drop 1 (take (thenIndex - 1) ("if":tokens)))))) (parseStm (drop thenIndex (take (elseIndex - 1) ("if":tokens))) []) (parseStm (take (incrementJust (elemIndex ")" postElseTokens)) postElseTokens) [])])
        _ -> parseStm (drop (incrementJust (elemIndex ";" postElseTokens)) postElseTokens) (statements ++ [SBranch (extractBoolExpr (parseLogicalAnd (removeOpeningParen (drop 1 (take (thenIndex - 1) ("if":tokens)))))) (parseStm (drop thenIndex (take (elseIndex - 1) ("if":tokens))) []) (parseStm (take (incrementJust (elemIndex ";" postElseTokens)) postElseTokens) [])])
parseStm ("while":tokens) statements = 
    let doIndex = incrementJust (elemIndex "do" ("while":tokens))
        postDoTokens = drop doIndex ("while":tokens)
    in case extractFirstToken postDoTokens of
        "(" -> parseStm (drop (incrementJust (elemIndex ")" postDoTokens)) postDoTokens) (statements ++ [While (extractBoolExpr (parseLogicalAnd (removeOpeningParen (drop 1 (take (doIndex - 1) ("while":tokens)))))) (parseStm (take (incrementJust (elemIndex ")" postDoTokens)) postDoTokens) [])])
        _ -> parseStm (drop (incrementJust (elemIndex ";" postDoTokens)) postDoTokens) (statements ++ [While (extractBoolExpr (parseLogicalAnd (removeOpeningParen (drop 1 (take (doIndex - 1) ("while":tokens)))))) (parseStm (take (incrementJust (elemIndex ";" postDoTokens)) postDoTokens) [])])

extractBoolExpr :: Maybe (Bexp, [String]) -> Bexp
extractBoolExpr maybeVal = case maybeVal of
    Just (expr, tokens) -> case tokens of
        [")"] -> expr
        [] -> expr
        _ -> error "Unexpected token sequence"
    Nothing -> error "Failed to parse boolean expression"

removeOpeningParen :: [String] -> [String]
removeOpeningParen tokens = case tokens of
    "(":xs -> xs
    _ -> tokens

extractFirstToken :: [String] -> String
extractFirstToken tokens = case tokens of
    [] -> error "Empty list, no first element"
    (firstToken:_) -> firstToken

parseIntegerConstant :: [String] -> Maybe (Aexp, [String])
parseIntegerConstant tokens@(firstToken:remainingTokens) = 
    let parsedNumber = readMaybe firstToken :: Maybe Integer
    in fmap (\num -> (IntConst num, remainingTokens)) parsedNumber
parseIntegerConstant _ = Nothing

parseMultiplyOrInteger :: [String] -> Maybe (Aexp, [String])
parseMultiplyOrInteger tokens = 
    parseIntegerConstant tokens >>= \parsedInt ->
        case parsedInt of
            (expr1, "*" : moreTokens) ->
                parseMultiplyOrInteger moreTokens >>= \parsedProd ->
                    case parsedProd of
                        (expr2, remainingTokens) -> Just (AMul expr1 expr2, remainingTokens)
            _ -> Just parsedInt

parseAexp :: [String] -> Maybe (Aexp, [String])
parseAexp tokens = 
    parseMultiplyOrInteger tokens >>= \parsedInt ->
        case parsedInt of
            (expr1, operator : moreTokens) 
                | operator `elem` ["+", "-"] -> 
                    let nextParse = parseAexp moreTokens
                        combine = if operator == "+" then AAdd else ASub
                    in nextParse >>= \(expr2, remainingTokens) -> Just (combine expr1 expr2, remainingTokens)
            _ -> Just parsedInt

parseIntegerOrParenthesizedExpr :: [String] -> Maybe (Aexp, [String])
parseIntegerOrParenthesizedExpr tokens = case tokens of
    [] -> Nothing
    "(" : rest -> 
        case parseArithmeticExpressions rest of
            Just (expr, ")" : remaining) -> Just (expr, remaining)
            _ -> Nothing
    token : remaining ->
        maybe (Just (Var token, remaining)) (\num -> Just (IntConst num, remaining)) (readMaybe token)

parseAexpParethesis :: [String] -> Maybe (Aexp, [String])
parseAexpParethesis tokens = do
    (expr1, restTokens) <- parseIntegerOrParenthesizedExpr tokens
    case restTokens of
        "*" : moreTokens -> do
            (expr2, remainingTokens) <- parseAexpParethesis moreTokens
            return (AMul expr1 expr2, remainingTokens)
        _ -> return (expr1, restTokens)

parseArithmeticExpressions :: [String] -> Maybe (Aexp, [String])
parseArithmeticExpressions tokens = 
    parseAexpParethesis tokens >>= continueParsing
    where
        continueParsing result@(expr1, operator : moreTokens)
            | operator `elem` ["+", "-"] =
                parseArithmeticExpressions moreTokens >>= \(expr2, remainingTokens) ->
                    let newExpr = if operator == "+" then AAdd expr1 expr2 else ASub expr1 expr2
                    in Just (newExpr, remainingTokens)
            | otherwise = Just result
        continueParsing result = Just result

parseBexp :: [String] -> Maybe (Bexp, [String])
parseBexp tokens =
    case tokens of
        ("(":restTokens) ->
            case parseLogicalAnd restTokens of
                Just (expression, ")":moreTokens) -> Just (expression, moreTokens)
                _ -> Nothing
        ("True":remaining) -> Just (BTru, remaining)
        ("False":remaining) -> Just (BFals, remaining)
        other ->
            case parseArithmeticExpressions other of
                Just (leftExpr, "<=":restOfTokens) ->
                    case parseArithmeticExpressions restOfTokens of
                        Just (rightExpr, remainingTokens) ->
                            Just (BLe leftExpr rightExpr, remainingTokens)
                        _ -> Nothing
                Just (leftExpr, "==":restOfTokens) ->
                    case parseArithmeticExpressions restOfTokens of
                        Just (rightExpr, remainingTokens) ->
                            Just (BEq leftExpr rightExpr, remainingTokens)
                        _ -> Nothing
                _ -> Nothing

parseNegationAndComparison :: [String] -> Maybe (Bexp, [String])
parseNegationAndComparison tokens = 
    case tokens of
        ("not":remainingTokens) ->
            case parseBexp remainingTokens of
                Just (parsedExpr, restOfTokens) ->
                    Just (BNot parsedExpr, restOfTokens)
                alternateResult -> alternateResult
        _ -> parseBexp tokens

parseEqualityAndNegation :: [String] -> Maybe (Bexp, [String])
parseEqualityAndNegation inputTokens =
  case parseNegationAndComparison inputTokens of
    Just (firstParsedExpression, "=" : remainingInput) ->
      case parseEqualityAndNegation remainingInput of
        Just (secondParsedExpression, remainingAfterParse) ->
          Just (BBoolEq firstParsedExpression secondParsedExpression, remainingAfterParse)
        _ -> Nothing
    otherCase -> otherCase


parseLogicalAnd :: [String] -> Maybe (Bexp, [String])
parseLogicalAnd tokens = 
  case parseEqualityAndNegation tokens of
    Just (expr, rest) -> parseAnd expr rest
    Nothing -> Nothing
  where
    parseAnd leftExpr ("and":restTokens) =
      case parseEqualityAndNegation restTokens of
        Just (rightExpr, remainingTokens) ->
          parseAnd (BAnd leftExpr rightExpr) remainingTokens
        Nothing -> Just (leftExpr, "and" : restTokens)
    parseAnd expr tokensLeft = Just (expr, tokensLeft)

incrementJust :: Num a => Maybe a -> a
incrementJust maybeVal = case maybeVal of
    Just val -> val + 1
    Nothing -> 0

parse :: String -> [Stm]
parse str = parseStm (lexer str) []

testParser :: String -> (String, String)
testParser programCode = (stack2Str stack, state2Str state)
  where (_,stack,state) = run(compile(parse programCode), createEmptyStack, createEmptyState)

main :: IO()
main = do
  print $ testAssembler [Push 10,Push 4,Push 3,Sub,Mult] == ("-10","") --correct
  print $ testAssembler [Fals,Push 3,Tru,Store "var",Store "a", Store "someVar"] == ("","a=3,someVar=False,var=True") --correct
  print $ testAssembler [Fals,Store "var",Fetch "var"] == ("False","var=False") --correct
  print $ testAssembler [Push (-20),Tru,Fals] == ("False,True,-20","") --correct
  print $ testAssembler [Push (-20),Tru,Tru,Neg] == ("False,True,-20","") --correct
  print $ testAssembler [Push (-20),Tru,Tru,Neg,Equ] == ("False,-20","") --correct
  print $ testAssembler [Push (-20),Push (-21), Le] == ("True","") --correct
  print $ testAssembler [Push 5,Store "x",Push 1,Fetch "x",Sub,Store "x"] == ("","x=4") --correct
  print $ testAssembler [Tru, Branch [Push 1, Push 4] [Push 2], Push 3] == ("3,4,1","") --correct
  print $ testAssembler [Push 10,Store "i",Push 1,Store "fact",Loop [Push 1,Fetch "i",Equ,Neg] [Fetch "i",Fetch "fact",Mult,Store "fact",Push 1,Fetch "i",Sub,Store "i"]] == ("","fact=3628800,i=1") --correct
  print $ testParser "x := 5; x := x - 1;" == ("", "x=4")
  print $ testParser "x := 0 - 2;" == ("", "x=-2")
  print $ testParser "if (not True and 2 <= 5 = 3 == 4) then x :=1; else y := 2;" == ("", "y=2")
  print $ testParser "x := 42; if x <= 43 then x := 1; else (x := 33; x := x+1;);" == ("", "x=1")
  print $ testParser "x := 42; if x <= 43 then x := 1; else x := 33; x := x+1;" == ("", "x=2")
  print $ testParser "x := 42; if x <= 43 then x := 1; else x := 33; x := x+1; z := x+x;" == ("", "x=2,z=4")
  print $ testParser "x := 44; if x <= 43 then x := 1; else (x := 33; x := x+1;); y := x*2;" == ("", "x=34,y=68")
  print $ testParser "x := 42; if x <= 43 then (x := 33; x := x+1;) else x := 1;" == ("", "x=34")
  print $ testParser "if (1 == 0+1 = 2+1 == 3) then x := 1; else x := 2;" == ("", "x=1")
  print $ testParser "if (1 == 0+1 = (2+1 == 4)) then x := 1; else x := 2;" == ("", "x=2")
  print $ testParser "x := 2; y := (x - 3)*(4 + 2*3); z := x +x*(2);" == ("", "x=2,y=-10,z=6")
  print $ testParser "i := 10; fact := 1; while (not(i == 1)) do (fact := fact * i; i := i - 1;);" == ("", "fact=3628800,i=1")
