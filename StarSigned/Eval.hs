module Eval where
import Syntax

-- EVALUATOR: runs a program one statement at a time.
-- Each statement takes the old Env (memory) and returns a new, updated Env.

-- The program's memory: lists of (name, value) pairs.
data Env = Env
    { charts   :: [(Var, [Placement])]  -- "celine" -> placements
    , aliases  :: [(Var, Var)]          -- loop variable: "friend" -> "maya"
    , vars     :: [(Var, Int)]          -- "score" -> 5
    , signVals :: [((Sign, Var), Int)]  -- (Aries, "luck") -> 3
    , output   :: [String]              -- lines printed so far
    }

emptyEnv :: Env
emptyEnv = Env [] [] [] [] []

-- Run a whole program and return everything it printed.
run :: Program -> [String]
run p = output (runBlock emptyEnv p)

-- Run statements in order; foldl passes each one the Env left by the last.
runBlock :: Env -> [Stmt] -> Env
runBlock env stmts = foldl evalStmt env stmts


-- ASTROLOGY FACTS

-- Which element a sign belongs to (guards: first True line wins).
elementOf :: Sign -> Element
elementOf s
    | s `elem` [Aries, Leo, Sagittarius]  = Fire
    | s `elem` [Taurus, Virgo, Capricorn] = Earth
    | s `elem` [Gemini, Libra, Aquarius]  = Air
    | otherwise                           = Water


-- LOOKUPS (lookup returns Just value if found, Nothing if not)

-- Turn a loop variable like "friend" into the real chart name.
chartName :: Env -> Var -> Var
chartName env name =
    case lookup name (aliases env) of
        Just real -> real
        Nothing   -> name

-- Find the sign of e.g. celine.moon (Nothing if missing).
signOf :: Env -> Var -> Planet -> Maybe Sign
signOf env name planet =
    case lookup (chartName env name) (charts env) of
        Just placements -> lookup planet placements
        Nothing         -> Nothing

-- Read a number variable; using one before "let" is an error.
getVar :: Env -> Var -> Int
getVar env x =
    case lookup x (vars env) of
        Just n  -> n
        Nothing -> error ("variable " ++ x ++ " was never created with let")

-- Store a number: filter removes the old value, then the new one is added.
setVar :: Var -> Int -> Env -> Env
setVar x n env = env { vars = (x, n) : filter (\(y, _) -> y /= x) (vars env) }

-- Set one planet's sign in a chart (removes the old placement first).
setPlacement :: [Placement] -> Placement -> [Placement]
setPlacement placements (planet, sign) =
    filter (\(p, _) -> p /= planet) placements ++ [(planet, sign)]

-- Read a sign value like Aries.luck; 0 if it was never set.
getSignVal :: Env -> Sign -> Var -> Int
getSignVal env sign prop =
    case lookup (sign, prop) (signVals env) of
        Just n  -> n
        Nothing -> 0

-- Add one line to the output.
addLine :: String -> Env -> Env
addLine line env = env { output = output env ++ [line] }


-- EXPRESSIONS: work out a number

evalExpr :: Env -> Expr -> Int
evalExpr _   (Num n)       = n
evalExpr env (Var x)       = getVar env x
evalExpr env (Plus e1 e2)  = evalExpr env e1 + evalExpr env e2
evalExpr env (Minus e1 e2) = evalExpr env e1 - evalExpr env e2
evalExpr env (SignValue sign prop) = getSignVal env sign prop

-- celine.sun.luck: find Celine's sun sign, then that sign's luck (0 if missing).
evalExpr env (PlacementValue name planet prop) =
    case signOf env name planet of
        Just sign -> getSignVal env sign prop
        Nothing   -> 0


-- CONDITIONS: work out True or False (missing chart/planet = False)

evalCond :: Env -> Condition -> Bool
evalCond env (IsElement name planet el) =
    case signOf env name planet of
        Just s  -> elementOf s == el
        Nothing -> False
evalCond env (InSign name planet sign) =
    signOf env name planet == Just sign
-- Look up both signs; _ catches the case where either is missing.
evalCond env (Same prop name1 planet1 name2 planet2) =
    case (signOf env name1 planet1, signOf env name2 planet2) of
        (Just s1, Just s2) -> sameBy prop s1 s2
        _                  -> False
evalCond env (Compare e1 op e2) =
    compareWith op (evalExpr env e1) (evalExpr env e2)
evalCond env (And c1 c2) = evalCond env c1 && evalCond env c2
evalCond env (Or c1 c2)  = evalCond env c1 || evalCond env c2
evalCond env (Not c)     = not (evalCond env c)

-- "same element" compares elements; "same sign" compares the signs.
sameBy :: Property -> Sign -> Sign -> Bool
sameBy SameElement s1 s2 = elementOf s1 == elementOf s2
sameBy SameSign    s1 s2 = s1 == s2

compareWith :: CompareOp -> Int -> Int -> Bool
compareWith Greater a b = a > b
compareWith Less    a b = a < b
compareWith Equals  a b = a == b


-- STATEMENTS: take the old Env, return a new Env

evalStmt :: Env -> Stmt -> Env
evalStmt env (ChartDeclaration name ps) =
    env { charts = (name, ps) : charts env }

-- update: apply each change to the chart, then save the new version.
evalStmt env (UpdateChart name changes) =
    let real = chartName env name
    in case lookup real (charts env) of
        Nothing  -> error ("chart " ++ real ++ " was never declared, so it can't be updated")
        Just old ->
            let updated = foldl setPlacement old changes
                others  = filter (\(n, _) -> n /= real) (charts env)
            in env { charts = (real, updated) : others }

evalStmt env (Let x e) =
    setVar x (evalExpr env e) env

-- let Aries.luck = 3: replace the old value for that (sign, name) pair.
evalStmt env (LetSign sign prop e) =
    let key = (sign, prop)
        n   = evalExpr env e
    in env { signVals = (key, n) : filter (\(k, _) -> k /= key) (signVals env) }

-- when: run the block only if the condition is True.
evalStmt env (WhenRule c body)
    | evalCond env c = runBlock env body
    | otherwise      = env

-- when ... otherwise: run one block or the other.
evalStmt env (WhenOtherwise c body1 body2)
    | evalCond env c = runBlock env body1
    | otherwise      = runBlock env body2

-- for each: run the body once per chart with "friend" set to that chart,
-- then remove the loop variable (other changes are kept).
evalStmt env (ForEach x names body) =
    let runOnce e name = runBlock (e { aliases = (x, name) : aliases e }) body
        finished = foldl runOnce env names
    in finished { aliases = aliases env }

evalStmt env (Add e x) =
    setVar x (getVar env x + evalExpr env e) env

evalStmt env (Subtract e x) =
    setVar x (getVar env x - evalExpr env e) env

-- say: turn each part into text and join them (concatMap = map, then join).
evalStmt env (Say parts) =
    addLine (concatMap (partText env) parts) env

evalStmt env (Print x) =
    addLine (x ++ " = " ++ show (getVar env x)) env

-- Text prints as-is; a loop variable prints its chart name; a number prints its value.
partText :: Env -> SayPart -> String
partText _   (Text s) = s
partText env (Value x) =
    case lookup x (aliases env) of
        Just chart -> chart
        Nothing    -> show (getVar env x)
