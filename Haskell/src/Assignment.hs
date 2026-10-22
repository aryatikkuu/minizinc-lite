module Assignment
    ( ADT (..)
    , Declaration (..)
    , Domain (..)
    , Expr (..)
    , Constraint (..)
    , CompareOperator (..)
    , SolverGoal (..)
    , miniZincParser
    , solveProblem
    , getTime
    ) where

import Control.Applicative ((<|>), many)
import Data.Maybe (listToMaybe)
import Data.Time (defaultTimeLocale, formatTime, getCurrentTime)

import Instances (Parser)
import Parser
    ( int, string, digit, alpha, is, stringTok, tok, charTok, sepBy, commaTok
    , eof, spaces )
import Control.Monad (guard)

--------------------------------------------------------------------------------
-- AST
--------------------------------------------------------------------------------

type Identifier = String

data ADT = ADT
    { declarations :: [Declaration]
    , constraints :: [Constraint]
    , solverGoal :: SolverGoal
    }
    deriving (Eq, Show)

data Declaration
    = ConstantDeclaration Identifier Expr
    | VariableDeclaration Identifier Domain
    | ArrayDeclaration Identifier Expr Domain
    deriving (Eq, Show)

data Domain
    = Range Expr Expr
    | Set [Int]
    deriving (Eq, Show)

data Expr
    = IntLit Int
    | Var Identifier
    | BinOp Operator Expr Expr
    | Macro Aggregate Items
    | Index Identifier Expr
    deriving (Eq, Show)

-- what goes inside a macro
data Items
    = Listed [Expr] -- [x, y, z]
    | WholeArray Identifier -- q
    | Generated Identifier Domain Expr -- (i in 1..n)(q[i] + i)
    deriving (Eq, Show)

data Operator
    = Plus
    | Times
    | Minus
    | Divide
    | Power
    deriving (Eq, Show)

data Aggregate
    = Sum
    | Min
    | Max
    deriving (Eq, Show)

data CompareOperator
    = OpEq
    | OpNotEq
    | OpLessEq
    | OpLess
    | OpGreater
    | OpGreaterEq
    deriving (Eq, Show)

data Constraint
    = Compare CompareOperator Expr Expr
    | AllDifferent Items
    | All Rules
    | Any Rules
    deriving (Eq, Show)

-- what goes inside all/any
data Rules
    = ListedRules [Constraint] -- [x < y, y < z]
    | GeneratedRules Identifier Domain Constraint -- (i in 1..n)(q[i] > 1)
    deriving (Eq, Show)

data SolverGoal
    = Satisfy
    | Maximize Expr
    | Minimize Expr
    deriving (Eq, Show)

--------------------------------------------------------------------------------
-- Parser
--------------------------------------------------------------------------------

-- Names and numbers

-- e.g. "wa", "x_1"
identifier :: Parser String
identifier = do
    first <- alpha
    rest <- many (alpha <|> digit <|> is '_')
    pure (first : rest)

-- "1..3" or "-m..n"
range :: Parser Domain
range = do
    low <- signed
    _ <- string ".."
    high <- signed
    pure (Range low high)

-- "{1, 3, 5}"
set :: Parser Domain
set = do
    _ <- charTok '{'
    nums <- sepBy (tok int) commaTok
    _ <- charTok '}'
    guard (allDiff nums)
    pure (Set nums)

-- Expressions

-- "2"
intLit :: Parser Expr
intLit = IntLit <$> int

-- "q[1]" or "q[i]"
indexExpr :: Parser Expr
indexExpr = do
    name <- identifier
    _ <- charTok '['
    index <- anyExpr
    _ <- charTok ']'
    pure (Index name index)

-- "x"
varExpr :: Parser Expr
varExpr = Var <$> identifier

-- number, macro, q[i], variable or brackets
expr :: Parser Expr
expr = intLit <|> macro <|> indexExpr <|> varExpr <|> brackets

-- "(x + 2)"
brackets :: Parser Expr
brackets = do
    _ <- charTok '('
    inside <- anyExpr
    _ <- charTok ')'
    pure inside

-- "[x + 1, y, z]"
listExpr :: Parser [Expr]
listExpr = do
    _ <- charTok '['
    inside <- sepBy anyExpr commaTok -- gives a list
    _ <- charTok ']'
    pure inside

-- "( p )": p inside round brackets
inParens :: Parser a -> Parser a
inParens p = do
    _ <- charTok '('
    inside <- p
    _ <- charTok ')'
    pure inside

-- "([x, y, z])", "(q)" or "(i in 1..n)(q[i] + i)"
macroItems :: Parser Items
macroItems = generator <|> inParens (listed <|> wholeArray)
  where
    listed = Listed <$> listExpr
    wholeArray = WholeArray <$> tok identifier

-- "i in 1..n"
loopPart :: Parser (Identifier, Domain)
loopPart = do
    name <- tok identifier
    _ <- stringTok "in"
    domain <- tok (range <|> set)
    pure (name, domain)

-- "(i in 1..n)(q[i] + i)": the loop, then the body
generator :: Parser Items
generator = do
    (name, domain) <- inParens loopPart
    body <- inParens anyExpr
    pure (Generated name domain body)

-- read some text, give back a value, e.g. symbol "+" Plus
symbol :: String -> a -> Parser a
symbol text value = do
    _ <- stringTok text
    pure value

-- + or -
additiveOp :: Parser Operator
additiveOp = symbol "+" Plus <|> symbol "-" Minus

-- * or /
multiplicativeOp :: Parser Operator
multiplicativeOp = symbol "*" Times <|> symbol "/" Divide

-- ^
powerOp :: Parser Operator
powerOp = symbol "^" Power

-- sum, min or max
aggregate :: Parser Aggregate
aggregate = symbol "sum" Sum <|> symbol "min" Min <|> symbol "max" Max

-- "sum([x, y, 3])"
macro :: Parser Expr
macro = do
    name <- aggregate
    items <- macroItems
    pure (Macro name items)

-- values joined by operators, e.g. "1 + 2 - 3"
chain :: Parser Expr -> Parser Operator -> Parser Expr
chain value operator = do
    left <- tok value
    parts <- many (do
        op <- tok operator
        right <- tok value
        pure (op, right))
    pure (foldl combine left parts)
  where
    combine acc (op, right) = BinOp op acc right

-- "1 + 2 - 3"
additive :: Parser Expr
additive = chain multiply additiveOp

-- "2 * x / 3"
multiply :: Parser Expr
multiply = chain signed multiplicativeOp

-- "2 ^ 3 ^ 2" = 2 ^ (3 ^ 2)
power :: Parser Expr
power = do
    base <- tok expr
    (do
        operator <- tok powerOp
        exponential <- power
        pure (BinOp operator base exponential))
      <|> pure base

-- a value with an optional minus: "-x" = 0 - x
signed :: Parser Expr
signed = (do
    _ <- charTok '-'
    expression <- signed
    pure (BinOp Minus (IntLit 0) expression))
  <|> power

-- any expression
anyExpr :: Parser Expr
anyExpr = additive

-- Declarations

-- "var 1..3: x;"
varDecl :: Parser Declaration
varDecl = do
    _ <- stringTok "var"
    domain <- tok (range <|> set)
    _ <- charTok ':'
    name <- identifier
    _ <- charTok ';'
    pure (VariableDeclaration name domain)

-- "array[1..n] of var 1..n: q;"
arrayDecl :: Parser Declaration
arrayDecl = do
    _ <- stringTok "array"
    _ <- charTok '['
    _ <- charTok '1' -- must be a literal 1
    _ <- stringTok ".."
    len <- signed -- the length, e.g. 5 or n
    _ <- charTok ']'
    _ <- stringTok "of"
    _ <- stringTok "var"
    domain <- tok (range <|> set)
    _ <- charTok ':'
    name <- identifier
    _ <- charTok ';'
    pure (ArrayDeclaration name len domain)

-- "int: n = 2 * 3 - 1;"
constDecl :: Parser Declaration
constDecl = do
    _ <- stringTok "int"
    _ <- charTok ':'
    name <- tok identifier
    _ <- charTok '='
    value <- anyExpr
    _ <- charTok ';'
    pure (ConstantDeclaration name value)

-- Constraints

-- one of = != <= < >= >
compareOp :: Parser CompareOperator
compareOp =
    symbol "=" OpEq
    <|> symbol "!=" OpNotEq
    <|> symbol "<=" OpLessEq
    <|> symbol "<" OpLess
    <|> symbol ">=" OpGreaterEq
    <|> symbol ">" OpGreater

-- "allDifferent([x, y, z])"
allDifferent :: Parser Constraint
allDifferent = do
    _ <- stringTok "allDifferent"
    items <- macroItems
    pure (AllDifferent items)

-- "all([x < y, y < z])" or "any(i in 1..n)(q[i] > 1)"
boolMacro :: Parser Constraint
boolMacro = do
    name <- symbol "all" All <|> symbol "any" Any
    rules <- macroRules
    pure (name rules)

-- "([x < y, y < z])" or "(i in 1..n)(q[i] > 1)"
macroRules :: Parser Rules
macroRules = ruleGenerator <|> inParens (ListedRules <$> listRule)

-- "(i in 1..n)(q[i] > 1)": the loop, then the rule
ruleGenerator :: Parser Rules
ruleGenerator = do
    (name, domain) <- inParens loopPart
    body <- inParens rule
    pure (GeneratedRules name domain body)

-- "[x < y, y < z]"
listRule :: Parser [Constraint]
listRule = do
    _ <- charTok '['
    inside <- sepBy rule commaTok
    _ <- charTok ']'
    pure inside

-- any rule, allDifferent first so it is not read as a variable
rule :: Parser Constraint
rule = allDifferent <|> boolMacro <|> compareRule

-- "x = 2"
compareRule :: Parser Constraint
compareRule = do
    left <- tok anyExpr
    operator <- compareOp
    right <- tok anyExpr
    pure (Compare operator left right)

-- "constraint x = 2;" or "constraint allDifferent([x, y]);"
constraint :: Parser Constraint
constraint = do
    _ <- stringTok "constraint"
    r <- rule
    _ <- charTok ';'
    pure r

-- Solve goal

-- "maximize x + y"
maximize :: Parser SolverGoal
maximize = do
    _ <- stringTok "maximize"
    expression <- anyExpr
    pure (Maximize expression)

-- "minimize x + y"
minimize :: Parser SolverGoal
minimize = do
    _ <- stringTok "minimize"
    expression <- anyExpr
    pure (Minimize expression)

-- satisfy, maximize or minimize
goal :: Parser SolverGoal
goal = symbol "satisfy" Satisfy <|> maximize <|> minimize

-- "solve satisfy;"
solve :: Parser SolverGoal
solve = do
    _ <- stringTok "solve"
    chosenGoal <- goal
    _ <- charTok ';'
    pure chosenGoal

-- Whole program

-- vars, then constraints, then solve, then nothing else
miniZincParser :: Parser ADT
miniZincParser = do
    _ <- spaces
    -- many = zero or more
    parsedDecls <- many (varDecl <|> constDecl <|> arrayDecl)
    parsedConstraints <- many constraint
    parsedGoal <- solve
    eof

    -- ranges valid, constants declared before use
    guard (validDecls [] parsedDecls)
    let names = map declName parsedDecls
    -- no name declared twice
    guard (allDiff names)
    -- rules and goal only use declared names
    guard (all (ruleOk names) parsedConstraints)
    guard (goalOk names parsedGoal)
    pure (ADT parsedDecls parsedConstraints parsedGoal)

--------------------------------------------------------------------------------
-- Solver
--------------------------------------------------------------------------------

type Binding = (Identifier, Int)

data ConstraintProblem = ConstraintProblem
    -- constants and their values
    { searchConstants :: [Binding]
    -- picked so far
    , solvedVars :: [Binding]
    -- still to pick
    , remainingDeclarations :: [Declaration]
    -- the rules to check
    , searchConstraints :: [Constraint]
    -- length of each array, e.g. ("q", 8)
    , arrayLengths :: [Binding]
    -- satisfy, maximize or minimize
    , searchGoal :: SolverGoal
    }

-- first answer (satisfy) or best answer (maximize, minimize)
solveProblem :: ADT -> Maybe [(String, Int)]
solveProblem adt = case solverGoal adt of
    Satisfy -> listToMaybe (map snd answers)
    Maximize _ -> if null answers
                    then Nothing
                    else Just (snd (maximum answers))
    Minimize _ -> if null answers
                    then Nothing
                    else Just (snd (minimum answers))
  where
    answers = search problem
    problem =
        ConstraintProblem
            { searchConstants = []
            , solvedVars = []
            , remainingDeclarations = declarations adt
            , searchConstraints = constraints adt
            , arrayLengths = []
            , searchGoal = solverGoal adt
            }

-- value to maximize or minimize (0 for satisfy)
score :: ConstraintProblem -> Maybe Int
score p = case searchGoal p of
    Satisfy -> Just 0
    Maximize expression -> evalExpr p expression
    Minimize expression -> evalExpr p expression

-- "q" and 2 -> "q[2]"
elementName :: Identifier -> Int -> Identifier
elementName name i = name ++ "[" ++ show i ++ "]"

-- try every value for each variable, keep valid answers
search :: ConstraintProblem -> [(Int, [Binding])]
search p = case remainingDeclarations p of
    -- all picked: keep it if every rule holds and the score worked
    [] -> case score p of
        Nothing -> []
        Just points ->
            if allSatisfied p then [(points, reverse (solvedVars p))] else []

    -- constant: work it out, remember it, carry on
    ConstantDeclaration name expression : rest ->
        case evalExpr p expression of
            Nothing -> []
            Just value ->
                search
                    p
                        { remainingDeclarations = rest
                        , searchConstants = (name, value) : searchConstants p
                        }

    -- variable: try each value, drop it as soon as a rule breaks
    VariableDeclaration name domain : rest -> do
        value <- domainValues p domain
        let next = p { remainingDeclarations = rest
                     , solvedVars = (name, value) : solvedVars p }
        guard (noneBroken next)
        search next

    -- array: swap it for q[1] .. q[n], then carry on
    ArrayDeclaration name len domain : rest ->
        case evalExpr p len of
            Nothing -> []
            Just n ->
                let elements = map makeVar [1 .. n]
                    makeVar i = VariableDeclaration (elementName name i) domain
                in search p { remainingDeclarations = elements ++ rest
                            , arrayLengths = (name, n) : arrayLengths p }

-- Range 1 3 -> [1,2,3], Set [1,3] -> [1,3]
domainValues :: ConstraintProblem -> Domain -> [Int]
domainValues p (Range lo hi) =
    case (evalExpr p lo, evalExpr p hi) of
        (Just low, Just high) -> [low .. high]
        _ -> []
domainValues _ (Set nums) = nums

-- Nothing if a name has no value yet, dividing by 0, or min/max of []
evalExpr :: ConstraintProblem -> Expr -> Maybe Int
evalExpr _ (IntLit n) = Just n
evalExpr p (Var x) = lookup x (searchConstants p) <|> lookup x (solvedVars p)
evalExpr p (BinOp op a b) = do
    left <- evalExpr p a
    right <- evalExpr p b
    applyOp op left right

-- work out every item, then sum/min/max them
evalExpr p (Macro agg items) = do
    nums <- evalItems p items
    guard (agg == Sum || not (null nums))
    pure (applyAggregate agg nums)
-- "q[i]": work out i, then look up "q[i]"
evalExpr p (Index name index) = do
    i <- evalExpr p index
    evalExpr p (Var (elementName name i))

-- work out every item into a number
evalItems :: ConstraintProblem -> Items -> Maybe [Int]
-- "[x, y, z]"
evalItems p (Listed exprs) = traverse (evalExpr p) exprs
-- "q": look up its length, then work out q[1] .. q[n]
evalItems p (WholeArray name) = do
    n <- lookup name (arrayLengths p)
    traverse (evalExpr p) (map element [1 .. n])
  where
    -- i -> q[i]
    element i = Index name (IntLit i)
-- "(i in 1..3)(q[i] + i)" -> work out q[1] + 1, q[2] + 2, q[3] + 3
evalItems p (Generated name domain body) =
    traverse bodyAt (domainValues p domain)
  where
    -- the body when i is this value
    bodyAt i = evalExpr (withLoopVar p name i) body

-- check every rule: True or False each
evalRules :: ConstraintProblem -> Rules -> Maybe [Bool]
-- "[x < y, y < z]"
evalRules p (ListedRules rules) = traverse (evalConstraint p) rules
-- "(i in 1..3)(q[i] > 1)" -> check q[1] > 1, q[2] > 1, q[3] > 1
evalRules p (GeneratedRules name domain body) =
    traverse bodyAt (domainValues p domain)
  where
    -- the rule when i is this value
    bodyAt i = evalConstraint (withLoopVar p name i) body

-- p, plus a loop variable as a constant, e.g. i = 2
withLoopVar :: ConstraintProblem -> Identifier -> Int -> ConstraintProblem
withLoopVar p name i = p { searchConstants = (name, i) : searchConstants p }

-- does the rule hold?
evalConstraint :: ConstraintProblem -> Constraint -> Maybe Bool
-- compare both sides
evalConstraint p (Compare op a b) =
    applyCompare op <$> evalExpr p a <*> evalExpr p b
-- work out every item, then check no repeats
evalConstraint p (AllDifferent items) = allDiff <$> evalItems p items
-- every rule must hold
evalConstraint p (All rules) = and <$> evalRules p rules
-- at least one rule must hold
evalConstraint p (Any rules) = or <$> evalRules p rules

-- no repeats: x isn't in the rest, and the rest has no repeats
allDiff :: Eq a => [a] -> Bool
allDiff [] = True
allDiff (x : xs) = x `notElem` xs && allDiff xs

-- turn each operator into its comparison
applyCompare :: CompareOperator -> Int -> Int -> Bool
applyCompare OpEq = (==)
applyCompare OpNotEq = (/=)
applyCompare OpLessEq = (<=)
applyCompare OpLess = (<)
applyCompare OpGreaterEq = (>=)
applyCompare OpGreater = (>)

-- what each macro does to the list
applyAggregate :: Aggregate -> [Int] -> Int
applyAggregate Sum = sum
applyAggregate Min = minimum
applyAggregate Max = maximum

-- + - * div ^ (Nothing if / 0 or negative power)
applyOp :: Operator -> Int -> Int -> Maybe Int
applyOp Plus a b = Just (a + b)
applyOp Times a b = Just (a * b)
applyOp Minus a b = Just (a - b)
applyOp Divide _ 0 = Nothing
applyOp Divide a b = Just (a `div` b)
applyOp Power a b
    | b < 0 = Nothing
    | otherwise = Just (a ^ b)

-- Validation

-- the name being declared
declName :: Declaration -> Identifier
declName (ConstantDeclaration name _) = name
declName (VariableDeclaration name _) = name
declName (ArrayDeclaration name _ _) = name

-- work out expression using only the constants so far
evalConst :: [Binding] -> Expr -> Maybe Int
evalConst constants expression = evalExpr p expression
  where
    p = ConstraintProblem
        { searchConstants = constants
        , solvedVars = []
        , remainingDeclarations = []
        , searchConstraints = []
        , arrayLengths = []
        , searchGoal = Satisfy
        }

-- go through the declarations in order, remembering constants
validDecls :: [Binding] -> [Declaration] -> Bool
validDecls _ [] = True

-- constant: its value must work out
validDecls constants (ConstantDeclaration name expression : remaining) =
    case evalConst constants expression of
        -- uses something not declared yet
        Nothing -> False
        -- remember it, keep going
        Just value -> validDecls ((name, value) : constants) remaining

-- range: both ends must work out, and low <= high
validDecls constants
    (VariableDeclaration _ (Range lowExpr highExpr) : remaining) =
    case (evalConst constants lowExpr, evalConst constants highExpr) of
        (Just low, Just high) ->
            low <= high && validDecls constants remaining
        _ -> False

-- set: already checked by the parser
validDecls constants (VariableDeclaration _ (Set _) : remaining) =
    validDecls constants remaining

-- array: length must work out and be at least 1
validDecls constants (ArrayDeclaration name len domain : remaining) =
    case evalConst constants len of
        Just n -> n >= 1 && validDecls constants asVariable
        Nothing -> False
  where
    -- check the domain like a normal var
    asVariable = VariableDeclaration name domain : remaining

-- every name in the expression is declared
exprOk :: [Identifier] -> Expr -> Bool
exprOk _ (IntLit _) = True
exprOk names (Var x) = x `elem` names
exprOk names (BinOp _ a b) = exprOk names a && exprOk names b
exprOk names (Macro _ items) = itemsOk names items
exprOk names (Index name index) = name `elem` names && exprOk names index

-- every name in the macro's items is declared
itemsOk :: [Identifier] -> Items -> Bool
itemsOk names (Listed exprs) = all (exprOk names) exprs
itemsOk names (WholeArray name) = name `elem` names
-- the loop variable counts as declared inside the body
itemsOk names (Generated name domain body) =
    domainOk names domain && exprOk (name : names) body

-- every name in a range is declared
domainOk :: [Identifier] -> Domain -> Bool
domainOk names (Range low high) = exprOk names low && exprOk names high
domainOk _ (Set _) = True

-- every name in the rule is declared
ruleOk :: [Identifier] -> Constraint -> Bool
ruleOk names (Compare _ a b) = exprOk names a && exprOk names b
ruleOk names (AllDifferent items) = itemsOk names items
ruleOk names (All rules) = rulesOk names rules
ruleOk names (Any rules) = rulesOk names rules

-- every name in all/any's rules is declared
rulesOk :: [Identifier] -> Rules -> Bool
rulesOk names (ListedRules rules) = all (ruleOk names) rules
-- the loop variable counts as declared inside the rule
rulesOk names (GeneratedRules name domain body) =
    domainOk names domain && ruleOk (name : names) body

-- every name in maximize/minimize is declared
goalOk :: [Identifier] -> SolverGoal -> Bool
goalOk _ Satisfy = True
goalOk names (Maximize expression) = exprOk names expression
goalOk names (Minimize expression) = exprOk names expression

-- do all rules hold?
allSatisfied :: ConstraintProblem -> Bool
allSatisfied p = all ((== Just True) . evalConstraint p) (searchConstraints p)

-- no rule is false yet
noneBroken :: ConstraintProblem -> Bool
noneBroken p = all ((/= Just False) . evalConstraint p) (searchConstraints p)

getTime :: IO String
getTime = formatTime defaultTimeLocale "%Y-%m-%dT%H-%M-%S" <$> getCurrentTime
