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

import Instances (ParseError (UnexpectedString), Parser)
import Parser (failed, int, string, digit, alpha, is, stringTok, tok, charTok)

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
    deriving (Eq, Show)

data Domain = Range Expr Expr
    deriving (Eq, Show)

data Expr
    = IntLit Int
    | Var Identifier
    | BinOp Operator Expr Expr
    deriving (Eq, Show)

data CompareOperator = OpEq | OpNotEq | OpLessEq
    deriving (Eq, Show)

data Constraint = Compare CompareOperator Expr Expr
    deriving (Eq, Show)

data SolverGoal 
    = Satisfy 
    | Maximize Expr
    deriving (Eq, Show)

data Operator
    = Plus
    | Times 
    | Minus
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

-- "1..3"
range :: Parser Domain
range = do
    low <- expr
    _ <- string ".."
    high <- expr
    pure (Range low high)

-- Expressions

-- "2"
intLit :: Parser Expr
intLit = IntLit <$> int

-- "x"
varExpr :: Parser Expr
varExpr = Var <$> identifier

-- number or variable
expr :: Parser Expr
expr = intLit <|> varExpr

-- "+"
opPlus :: Parser Operator
opPlus = do
    _ <- charTok '+'
    pure Plus

-- "-"
opMinus :: Parser Operator
opMinus = do
    _ <- charTok '-'
    pure Minus

-- "*"
opTimes :: Parser Operator
opTimes = do
    _ <- charTok '*'
    pure Times

-- + or -
additiveOp :: Parser Operator
additiveOp = opPlus <|> opMinus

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

-- "250*b"
multiply :: Parser Expr
multiply = chain expr opTimes

-- any expression
anyExpr :: Parser Expr
anyExpr = additive


-- Declarations

-- "var 1..3: x;"
varDecl :: Parser Declaration
varDecl = do
    _ <- stringTok "var"
    domain <- tok range
    _ <- charTok ':'
    name <- identifier
    _ <- charTok ';'
    pure (VariableDeclaration name domain)

-- "int: nc = 3;"
constDecl :: Parser Declaration
constDecl = do
    _ <- stringTok "int"
    _ <- charTok ':'
    name <- tok identifier
    _ <- charTok '='
    value <- intLit
    _ <- charTok ';'
    pure (ConstantDeclaration name value)

-- Constraints

-- "="
opEq :: Parser CompareOperator
opEq = do
    _ <- charTok '='
    pure OpEq

-- "!="
opNotEq :: Parser CompareOperator
opNotEq = do
    _ <- stringTok "!="
    pure OpNotEq

-- "<="
opLessEq :: Parser CompareOperator
opLessEq = do
    _ <- stringTok "<="
    pure OpLessEq

-- one of =, !=, <=
compareOp :: Parser CompareOperator
compareOp = opEq <|> opNotEq <|> opLessEq

-- "constraint x = 2;"
constraint :: Parser Constraint
constraint = do
    _ <- stringTok "constraint"
    left <- tok anyExpr
    operator <- compareOp
    right <- tok anyExpr
    _ <- charTok ';'
    pure (Compare operator left right)

-- Solve goal

-- any valid answer
satisfy :: Parser SolverGoal
satisfy = do
    _ <- stringTok "satisfy"
    pure Satisfy

-- "maximize x + y"
maximize :: Parser SolverGoal
maximize = do
    _ <- stringTok "maximize"
    expression <- anyExpr
    pure (Maximize expression)

-- satisfy or maximize
goal :: Parser SolverGoal
goal = satisfy <|> maximize

-- "solve satisfy;"
solve :: Parser SolverGoal
solve = do
    _ <- stringTok "solve"
    chosenGoal <- goal
    _ <- charTok ';'
    pure chosenGoal

-- Whole program

-- vars, then constraints, then solve
miniZincParser :: Parser ADT
miniZincParser = do
    -- many = zero or more
    parsedDecls <- many (varDecl <|> constDecl)
    parsedConstraints <- many constraint
    parsedGoal <- solve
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
    -- satisfy or maximize
    , searchGoal :: SolverGoal
    }

-- first answer (satisfy) or best answer (maximize)
solveProblem :: ADT -> Maybe [(String, Int)]
solveProblem adt = case solverGoal adt of
    Satisfy -> listToMaybe (map snd (search problem))
    Maximize _ -> if null (search problem)
                      then Nothing
                      else Just (snd (maximum (search problem)))
  where
    problem =
        ConstraintProblem
            { searchConstants = []
            , solvedVars = []
            , remainingDeclarations = declarations adt
            , searchConstraints = constraints adt
            , searchGoal = solverGoal adt
            }

-- value to maximize (0 for satisfy)
score :: ConstraintProblem -> Maybe Int
score p = case searchGoal p of
    Satisfy -> Just 0
    Maximize e -> evalExpr p e

-- try every value for each variable, keep valid answers
search :: ConstraintProblem -> [(Maybe Int, [Binding])]
search p = case remainingDeclarations p of
    [] -> if allSatisfied p then [(score p, reverse (solvedVars p))] else []
    ConstantDeclaration name e : rest ->
        case evalExpr p e of
            Nothing -> []
            Just v ->
                search
                    p
                        { remainingDeclarations = rest
                        , searchConstants = (name, v) : searchConstants p
                        }
    VariableDeclaration name dom : rest -> do
        v <- domainValues p dom
        search
            p
                { remainingDeclarations = rest
                , solvedVars = (name, v) : solvedVars p
                }

-- Range 1 3 -> [1,2,3]
domainValues :: ConstraintProblem -> Domain -> [Int]
domainValues p (Range lo hi) = 
    case (evalExpr p lo, evalExpr p hi) of
        (Just low, Just high) -> [low .. high]
        _ -> []

-- Nothing if a variable has no value yet
evalExpr :: ConstraintProblem -> Expr -> Maybe Int
evalExpr p (IntLit n) = Just n
evalExpr p (Var x) = lookup x (searchConstants p) <|> lookup x (solvedVars p)
evalExpr p (BinOp op a b) = applyOp op <$> evalExpr p a <*> evalExpr p b

-- does the rule hold?
evalConstraint :: ConstraintProblem -> Constraint -> Maybe Bool
evalConstraint p (Compare op a b) =
    applyCompare op <$> evalExpr p a <*> evalExpr p b

-- OpEq -> (==), OpNotEq -> (/=), OpLessEq -> (<=)
applyCompare :: CompareOperator -> Int -> Int -> Bool
applyCompare OpEq = (==)
applyCompare OpNotEq = (/=)
applyCompare OpLessEq = (<=)

-- Plus -> (+), Times -> (*), Minus -> (-)
applyOp :: Operator -> Int -> Int -> Int
applyOp Plus = (+)
applyOp Times = (*)
applyOp Minus = (-)

-- do all rules hold?
allSatisfied :: ConstraintProblem -> Bool
allSatisfied p = all ((== Just True) . evalConstraint p) (searchConstraints p)

getTime :: IO String
getTime = formatTime defaultTimeLocale "%Y-%m-%dT%H-%M-%S" <$> getCurrentTime
