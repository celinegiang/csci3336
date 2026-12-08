module Eval where
import Syntax

-- EVALUATOR
--
-- The evaluator runs a program one statement at a time and keeps
-- track of everything the program has stored so far in an Env.
--
-- KEY IDEA: Haskell never changes a value in place. Each statement
-- takes the old Env and returns a NEW Env. The next statement then
-- starts from that new Env.

-- The program's memory.
-- Each field is a list of pairs (name, value), searched with lookup.
-- The { field :: type } style is called "record syntax": it names
-- each field so we can read it (charts env) or copy-and-change it
-- (env { charts = ... }).
data Env = Env
    { charts  :: [(Var, [Placement])]   -- declared charts:    "celine" -> placements
    , aliases :: [(Var, Var)]           -- loop variables:     "friend" -> "maya"
    , vars    :: [(Var, Int)]           -- number variables:   "score"  -> 5
    , signVals :: [((Sign, Var), Int)]  -- sign values:        (Aries, "luck") -> 3
    , output  :: [String]               -- lines printed so far
    }

-- The memory before the program starts: everything empty.
emptyEnv :: Env
emptyEnv = Env [] [] [] [] []

-- Run a whole program and return everything it printed.
run :: Program -> [String]
run p = output (runBlock emptyEnv p)

-- Run a list of statements in order.
-- foldl f start list applies f to start and the first item, then
-- applies f to that result and the second item, and so on:
--   foldl evalStmt env [s1, s2, s3]
--   = evalStmt (evalStmt (evalStmt env s1) s2) s3
-- So each statement gets the Env left behind by the one before it.
runBlock :: Env -> [Stmt] -> Env
runBlock env stmts = foldl evalStmt env stmts


-- ASTROLOGY FACTS

-- Which element a sign belongs to.
-- The | lines are "guards": checked top to bottom, the first True one wins.
-- `elem` (in backticks) checks if a value is in a list:
--   s `elem` [Aries, Leo, Sagittarius]  means  "is s one of these?"
-- otherwise is just True, a catch-all for the last case.
elementOf :: Sign -> Element
elementOf s
    | s `elem` [Aries, Leo, Sagittarius]  = Fire
    | s `elem` [Taurus, Virgo, Capricorn] = Earth
    | s `elem` [Gemini, Libra, Aquarius]  = Air
    | otherwise                           = Water


-- LOOKING THINGS UP
--
-- lookup key list finds the value paired with key. It returns a Maybe:
--   Just value  if the key was found
--   Nothing     if it wasn't
-- "case ... of" handles both possibilities.

-- A loop variable like "friend" stands for a chart name.
-- If name is a loop variable, return the chart it stands for;
-- otherwise name is already a real chart name.
chartName :: Env -> Var -> Var
chartName env name =
    case lookup name (aliases env) of
        Just real -> real
        Nothing   -> name

-- Find the sign of e.g. celine.moon.
-- Nothing if the chart doesn't exist or doesn't have that planet.
signOf :: Env -> Var -> Planet -> Maybe Sign
signOf env name planet =
    case lookup (chartName env name) (charts env) of
        Just placements -> lookup planet placements
        Nothing         -> Nothing

-- Read a number variable. Using one before "let" is an error.
getVar :: Env -> Var -> Int
getVar env x =
    case lookup x (vars env) of
        Just n  -> n
        Nothing -> error ("variable " ++ x ++ " was never created with let")

-- Store a number, replacing any old value with the same name.
--   \(y, _) -> y /= x   is a lambda (a small unnamed function):
--                       "keep a pair only if its name isn't x"
--   filter              keeps only the pairs where the lambda is True,
--                       which removes the old value of x
--   (x, n) : ...        puts the new pair at the front of the list
--   env { vars = ... }  a copy of env with only vars changed
setVar :: Var -> Int -> Env -> Env
setVar x n env = env { vars = (x, n) : filter (\(y, _) -> y /= x) (vars env) }

-- Set one planet's sign in a chart (used by update).
-- Same trick as setVar: remove the planet's old placement (if any),
-- then add the new one at the end with ++.
setPlacement :: [Placement] -> Placement -> [Placement]
setPlacement placements (planet, sign) =
    filter (\(p, _) -> p /= planet) placements ++ [(planet, sign)]

-- Read a sign value like Aries.luck.
-- The key is a pair (sign, property name), so lookup finds the
-- value stored for exactly that sign AND that property.
-- If it was never set with let, the default is 0.
getSignVal :: Env -> Sign -> Var -> Int
getSignVal env sign prop =
    case lookup (sign, prop) (signVals env) of
        Just n  -> n
        Nothing -> 0

-- Add one line to the program's output.
addLine :: String -> Env -> Env
addLine line env = env { output = output env ++ [line] }


-- EXPRESSIONS: work out a number
-- Recursive: Plus and Minus evaluate both sides first.

evalExpr :: Env -> Expr -> Int
evalExpr _   (Num n)       = n                 -- a number is itself
evalExpr env (Var x)       = getVar env x      -- a variable is its stored value
evalExpr env (Plus e1 e2)  = evalExpr env e1 + evalExpr env e2
evalExpr env (Minus e1 e2) = evalExpr env e1 - evalExpr env e2

-- Aries.luck: read the value stored for that sign (0 if never set)
evalExpr env (SignValue sign prop) = getSignVal env sign prop

-- celine.sun.luck: two lookups chained together
--   1. signOf finds Celine's sun sign (e.g. Gemini)
--   2. getSignVal finds that sign's luck (e.g. Gemini.luck)
-- If the chart or planet is missing, the value is 0.
evalExpr env (PlacementValue name planet prop) =
    case signOf env name planet of
        Just sign -> getSignVal env sign prop
        Nothing   -> 0


-- CONDITIONS: work out True or False
-- If a chart or planet is missing, the check is just False
-- (it doesn't crash the program).

evalCond :: Env -> Condition -> Bool

-- celine.sun is air: find the sign, then check its element
evalCond env (IsElement name planet el) =
    case signOf env name planet of
        Just s  -> elementOf s == el
        Nothing -> False

-- celine.moon in Cancer: is the sign exactly Cancer?
evalCond env (InSign name planet sign) =
    signOf env name planet == Just sign

-- celine.sun same element as jorge.sun: find both signs and compare.
-- Matching on a pair (s1, s2) lets us check both lookups at once;
-- _ catches every other case (either one missing).
evalCond env (Same prop name1 planet1 name2 planet2) =
    case (signOf env name1 planet1, signOf env name2 planet2) of
        (Just s1, Just s2) -> sameBy prop s1 s2
        _                  -> False

-- score > 4: evaluate both numbers, then compare
evalCond env (Compare e1 op e2) =
    compareWith op (evalExpr env e1) (evalExpr env e2)

-- and / or / not map directly onto Haskell's &&, || and not
evalCond env (And c1 c2) = evalCond env c1 && evalCond env c2
evalCond env (Or c1 c2)  = evalCond env c1 || evalCond env c2
evalCond env (Not c)     = not (evalCond env c)

-- "same element" compares elements; "same sign" compares the signs themselves
sameBy :: Property -> Sign -> Sign -> Bool
sameBy SameElement s1 s2 = elementOf s1 == elementOf s2
sameBy SameSign    s1 s2 = s1 == s2

-- Turn a CompareOp from the AST into the real Haskell comparison
compareWith :: CompareOp -> Int -> Int -> Bool
compareWith Greater a b = a > b
compareWith Less    a b = a < b
compareWith Equals  a b = a == b


-- STATEMENTS: take the old Env, return a new Env

evalStmt :: Env -> Stmt -> Env

-- chart: add the new chart to the front of the charts list
evalStmt env (ChartDeclaration name ps) =
    env { charts = (name, ps) : charts env }

-- update: find the chart, apply each change, save the new version.
--   real     the actual chart name (works with loop variables too)
--   foldl setPlacement old changes  applies the changes one by one
--   others   every other chart, unchanged
evalStmt env (UpdateChart name changes) =
    let real = chartName env name
    in case lookup real (charts env) of
        Nothing  -> error ("chart " ++ real ++ " was never declared, so it can't be updated")
        Just old ->
            let updated = foldl setPlacement old changes
                others  = filter (\(n, _) -> n /= real) (charts env)
            in env { charts = (real, updated) : others }

-- let: work out the number and store it (replaces any old value)
evalStmt env (Let x e) =
    setVar x (evalExpr env e) env

-- let Aries.luck = 3: store a value for a sign.
-- Same trick as setVar: remove the old value for this (sign, property)
-- pair, then put the new one at the front.
evalStmt env (LetSign sign prop e) =
    let key = (sign, prop)
        n   = evalExpr env e
    in env { signVals = (key, n) : filter (\(k, _) -> k /= key) (signVals env) }

-- when (no otherwise): run the block only if the condition is True
evalStmt env (WhenRule c body)
    | evalCond env c = runBlock env body
    | otherwise      = env                 -- nothing happens; memory unchanged

-- when ... otherwise: run one block or the other
evalStmt env (WhenOtherwise c body1 body2)
    | evalCond env c = runBlock env body1
    | otherwise      = runBlock env body2

-- for each: run the body once per chart name.
--   let ... in      defines local helpers, then uses them
--   runOnce         one pass: record "friend means <name>", then run the body
--   foldl           does runOnce for each name in order, carrying the
--                   Env forward (that's how best remembers the top score)
--   at the end we put back the old aliases, so the loop variable
--   stops existing after the loop, but variable changes are kept
evalStmt env (ForEach x names body) =
    let runOnce e name = runBlock (e { aliases = (x, name) : aliases e }) body
        finished = foldl runOnce env names
    in finished { aliases = aliases env }

-- add / subtract: read the old value, change it, store it back
evalStmt env (Add e x) =
    setVar x (getVar env x + evalExpr env e) env

evalStmt env (Subtract e x) =
    setVar x (getVar env x - evalExpr env e) env

-- say: turn every part into text and join them into one line.
-- concatMap f list = apply f to every item, then join the results.
evalStmt env (Say parts) =
    addLine (concatMap (partText env) parts) env

-- print: show a variable as "name = value"
evalStmt env (Print x) =
    addLine (x ++ " = " ++ show (getVar env x)) env

-- Turn one piece of a say statement into text.
--   "text"          prints as-is
--   a loop variable prints the chart it stands for (e.g. maya)
--   a number var    prints its value (show turns 6 into "6")
partText :: Env -> SayPart -> String
partText _   (Text s) = s
partText env (Value x) =
    case lookup x (aliases env) of
        Just chart -> chart
        Nothing    -> show (getVar env x)
