# FEUP - PFL

Functional and Logic Programming TP2 based on Haskell language.

This project is an implementation of the parsing + compiling of a simple imperative language.

## Group Identification

Group T06_G03

José Pedro Soares de Oliveira - up202108764 - Participation:50%

Pedro de Teixeira Lopes Basílio Plácido- up202107987 - Participation:50%

## Part 1 - Assembler

The assembler functions as a low-level machine equipped with the `Code` for execution, an Evaluation Stack designed for the assessment of integer numbers and booleans, and a Storage system for maintaining variables along with their corresponding values.

To initiate the project, we established specific Data and Types that will be utilized throughout its entirety:

```haskell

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

```

In the Specification file, we find the predefined data `Inst` and type `Code`.

We have independently defined the data `StackValue`, which consists of either `IntVal Integer` or `BoolVal String`. This design enables the incorporation of two distinct data types within the Stack, where Stack itself is a list of StackValue.

The `State` type is essentially a tuple comprising String + StackTypes. This structure mirrors the rationale behind the Stack, facilitating the association of a variable with either an Integer or a Boolean.

And now we have the following and relevant functions:


- ```createEmptyStack :: Stack```: This function creates an empty Stack.

- ```boolToString :: Bool -> String``` : This function converts a boolean value (`Bool`) to a specific string representation.

- ```stackValueToString :: StackValue -> String``` : This function converts a `StackValue` into its string representation.

- ```stack2Str :: Stack -> String``` : This function converts a `Stack` (a list of `StackValue`) into a single string representation, where each element of the stack is converted to a string and then concatenated with commas separating them.

- ```createEmptyState :: State```: This function is designed to initialize an empty state. 

- ```statePairToString :: (String, StackValue) -> String``` : This function converts a pair consisting of a string and a `StackValue` into a string representation. It is tailored to handle pairs where the first element is a variable name (as a `String`) and the second element is a `StackValue` (which can be either an integer or a boolean value in this context). 

- ```state2Str :: State -> String``` : This function converts a `State` (which is likely a list of tuples, each consisting of a `String` and a `StackValue`) into a single string representation. 

- ```run :: (Code, Stack, State) -> (Code, Stack, State)``` : This function  is a core part of an interpreter for a stack-based language. It simulates the execution of a sequence of instructions (`Code`), manipulates a runtime stack (`Stack`), and handles a state (`State`) that likely consists of variable bindings. 

- ```testAssembler :: Code -> (String, String)``` : This function tests an assembler by executing a given set of instructions (`Code`) and then returning the final stack and state as strings for inspection or debugging.

## Part 2 - Compiler

In this segment of the project, we focus on a concise imperative programming language that incorporates arithmetic and boolean expressions, as well as statements. These statements include assignments like x := a, sequential statements (instr1 ; instr2), if-then-else constructs, and while loops.

The objective here is to devise a translation (or compiler) that converts programs written in this language into lists of instructions compatible with the previously mentioned machine.

To initiate this process, we start by defining the Data and Types that will be utilized in this part of the project:


```haskell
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
```

As instructed, we established Aexp to represent arithmetic expressions (including their constants), Bexp for boolean expressions (inclusive of their constants), and Stm for various statements and constructs.

And now we have the following and relevant functions:

- ```lexer :: String -> [String]``` : This function process input text and break it down into a list of tokens, which are meaningful sequences of characters like words or numbers. This function, `lexer`, takes a string and returns a list of tokens.

- ```parseStm :: [String] -> [Stm] -> [Stm]``` : This function processes a list of token strings ([`String`]) and constructs a list of statements ([`Stm`]).

- ```parseAexp :: [String] -> Maybe (Aexp, [String])``` : This function is a part of a parser that processes a list of tokens to construct an arithmetic expression (`Aexp`) and returns any remaining unprocessed tokens. It specifically handles parsing expressions involving summation, subtraction, or product operations, as well as individual integers.

- ```parseAexpParethesis :: [String] -> Maybe (Aexp, [String])``` : This function is part of a parser that processes a list of string tokens to create an arithmetic expression (`Aexp`). This function extends the capabilities of `parseAexp` by also handling parentheses in expressions.

- ```parseBexp :: [String] -> Maybe (Bexp, [String])``` : This function is a part of a parser for boolean expressions (`Bexp`). It handles the parsing of logical "and" conjunctions in a list of string tokens representing a boolean expression.


Then we created a compiler that translates abstract syntax trees (ASTs) of our language into a sequence of instructions, denoted as `Code`. Our language adeptly manages various structures, such as arithmetic and boolean expressions, variable assignments, as well as conditional branches and loops.

The `compA` function is responsible for compiling arithmetic expressions (`Aexp`) into `Code`.

The `compB` function is designed to compile boolean expressions (`Bexp`), functioning in a manner akin to `compA`, yet it focuses specifically on boolean expressions. This includes handling various boolean operations.

The `compile` function is tasked with transforming a series of statements (referred to as `Program`) into a sequence of instructions, known as `Code`. It accomplishes this by applying the `compileStm` function to each statement in the list and then amalgamating the resultant instruction lists.

The `compileStm` function is responsible for compiling individual statements (`Stm`).