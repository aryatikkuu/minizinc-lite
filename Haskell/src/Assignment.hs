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

data Domain = Range Int Int
    deriving (Eq, Show)

data Expr
    = IntLit Int
    | Var Identifier
    | Add Expr Expr
    deriving (Eq, Show)

data CompareOperator = OpEq
    deriving (Eq, Show)

data Constraint = Compare CompareOperator Expr Expr
    deriving (Eq, Show)

data SolverGoal 
    = Satisfy 
    | Maximize Expr
    deriving (Eq, Show)

--------------------------------------------------------------------------------
-- Parser
--------------------------------------------------------------------------------

-- Names and numbers

identifier :: Parser String
identifier = do
    first <- alpha
    rest <- many (alpha <|> digit <|> is '_')
    pure (first : rest)

range :: Parser Domain
range = do
    low <- int
    _ <- string ".."
    high <- int
    pure (Range low high)

-- Expressions

intLit :: Parser Expr
intLit = IntLit <$> int

varExpr :: Parser Expr
varExpr = Var <$> identifier

expr :: Parser Expr
expr = intLit <|> varExpr

add :: Parser Expr
add = do
    left <- tok expr
    _ <- charTok '+'
    right <- expr
    pure (Add left right)

-- Declarations

varDecl :: Parser Declaration
varDecl = do
    _ <- stringTok "var"
    domain <- tok range
    _ <- charTok ':'
    name <- identifier
    _ <- charTok ';'
    pure (VariableDeclaration name domain)

-- Constraints

constraint :: Parser Constraint
constraint = do
    _ <- stringTok "constraint"
    left <- tok varExpr
    _ <- charTok '='
    right <- intLit
    _ <- charTok ';'
    pure (Compare OpEq left right)

-- Solve goal

satisfy :: Parser SolverGoal
satisfy = do
    _ <- stringTok "satisfy"
    pure Satisfy

maximize :: Parser SolverGoal
maximize = do
    _ <- stringTok "maximize"
    expression <- add
    pure (Maximize expression)

goal :: Parser SolverGoal
goal = satisfy <|> maximize

solve :: Parser SolverGoal
solve = do
    _ <- stringTok "solve"
    chosenGoal <- goal
    _ <- charTok ';'
    pure chosenGoal

-- Whole program

miniZincParser :: Parser ADT
miniZincParser = do
    --reads zero or many var lines and result is a list
    parsedDecls <- many varDecl
    --reads zero or many constraint lines and result is a list
    parsedConstraints <- many constraint
    parsedGoal <- solve
    pure (ADT parsedDecls parsedConstraints parsedGoal)

--------------------------------------------------------------------------------
-- Solver
--------------------------------------------------------------------------------

type Binding = (Identifier, Int)

data ConstraintProblem = ConstraintProblem
    --constants (not used yet)
    { searchConstants :: [Binding]
    --variables already picked
    , solvedVars :: [Binding]
    --	variables still to pick a value for
    , remainingDeclarations :: [Declaration]
    --	the rules to check
    , searchConstraints :: [Constraint]
    --maximimise x + y
    , searchGoal :: SolverGoal
    }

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

score :: ConstraintProblem -> Maybe Int
score p = case searchGoal p of
    Satisfy -> Just 0
    Maximize e -> evalExpr p e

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

domainValues :: ConstraintProblem -> Domain -> [Int]
domainValues p (Range lo hi) = [lo..hi]

evalExpr :: ConstraintProblem -> Expr -> Maybe Int
evalExpr p (IntLit n) = Just n
evalExpr p (Var x) = lookup x (searchConstants p) <|> lookup x (solvedVars p)
evalExpr p (Add a b) = (+) <$> evalExpr p a <*> evalExpr p b

evalConstraint :: ConstraintProblem -> Constraint -> Maybe Bool
evalConstraint p (Compare op a b) = applyCompare op <$> evalExpr p a <*> evalExpr p b

applyCompare :: CompareOperator -> Int -> Int -> Bool
applyCompare OpEq = (==)

allSatisfied :: ConstraintProblem -> Bool
allSatisfied p = all ((== Just True) . evalConstraint p) (searchConstraints p)

getTime :: IO String
getTime = formatTime defaultTimeLocale "%Y-%m-%dT%H-%M-%S" <$> getCurrentTime
