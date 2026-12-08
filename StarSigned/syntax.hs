module Syntax where
import Data.List (intercalate)

-- CONTEXT FREE GRAMMAR

{-

<program> -> <stmt> | <stmt> <program>

<stmt> -> <chart_decl>
        | <update>
        | <let>
        | <rule>
        | <loop>
        | <action>

-- Charts

<chart_decl> -> chart <identifier> { <placements> }

<update> -> update <identifier> { <placements> }

<placements> -> <placement> | <placement> , <placements>

<placement> -> <planet> in <sign>

<planet> -> sun | moon | rising

<sign> -> Aries | Taurus | Gemini | Cancer
        | Leo | Virgo | Libra | Scorpio
        | Sagittarius | Capricorn
        | Aquarius | Pisces

<element> -> fire | earth | air | water

-- Storing numbers

<let> -> let <identifier> = <expr>
       | let <sign> . <identifier> = <expr>

<expr> -> <expr> + <term> | <expr> - <term> | <term>

<term> -> <number>
        | <identifier>
        | <sign> . <identifier>
        | <identifier> . <planet> . <identifier>

-- Sign values: let Aries.luck = 3 (unset values are 0).
-- celine.sun.luck = the luck of Celine's sun sign.

-- Rules (with optional otherwise)

<rule> -> when <condition> => <block> end
        | when <condition> => <block> otherwise => <block> end

<block> -> <stmt> | <stmt> <block>

-- Loop over charts

<loop> -> for each <identifier> in <id_list> => <block> end

<id_list> -> <identifier> | <identifier> , <id_list>

-- Actions

<action> -> add <expr> to <identifier>
          | subtract <expr> from <identifier>
          | say <parts>
          | print <identifier>

<parts> -> <part> | <part> <parts>

<part> -> <string> | <identifier>

-- Conditions

<condition> -> <condition> or <and_cond> | <and_cond>

<and_cond> -> <and_cond> and <not_cond> | <not_cond>

<not_cond> -> not <not_cond> | <atom>

<atom> -> <identifier> . <planet> is <element>
        | <identifier> . <planet> in <sign>
        | <identifier> . <planet> same <property> as <identifier> . <planet>
        | <expr> <compare> <expr>
        | ( <condition> )

<property> -> element | sign

<compare> -> > | < | ==

-- Lexical rules

<identifier> -> <letter> | <letter> <identifier>     (not a keyword or sign name)

<number> -> <digit> | <digit> <number>

<string> -> " <characters> "

<characters> -> <character> <characters> | epsilon

<character> -> <letter> | <digit> | <space> | <symbol>

<space> -> " "

<letter> -> a | b | c | ... | z | A | B | C | ... | Z

<digit> -> 0 | 1 | 2 | 3 | 4 | 5 | 6 | 7 | 8 | 9

<symbol> -> . | , | ! | ? | ' | - | :

Precedence (weakest to strongest): or, and, not.
Rules and loops end with "end" so it's clear where each block stops.

-}

-- ABSTRACT SYNTAX TREE (AST)

-- A program is a list of statements (type = a new name for an existing type).
type Program = [Stmt]

-- Names of charts and variables.
type Var = String

-- Planetary placements
data Planet
    = Sun
    | Moon
    | Rising
    deriving (Eq)

-- Zodiac signs
data Sign
    = Aries | Taurus | Gemini | Cancer
    | Leo | Virgo | Libra | Scorpio
    | Sagittarius | Capricorn
    | Aquarius | Pisces
    deriving (Eq, Show)   -- derived: sign names already match the language

-- Four astrological elements
data Element
    = Fire
    | Earth
    | Air
    | Water
    deriving (Eq)

-- A placement is a pair: (Sun, Aquarius) = "sun in Aquarius"
type Placement = (Planet, Sign)

-- What two placements can share
data Property
    = SameElement        -- element
    | SameSign           -- sign
    deriving (Eq)

-- Number expressions
data Expr
    = Num Int            -- 3
    | Var Var            -- score
    | Plus Expr Expr     -- e + e
    | Minus Expr Expr    -- e - e
    | SignValue Sign Var                 -- Aries.luck
    | PlacementValue Var Planet Var      -- celine.sun.luck
    deriving (Eq)

-- Comparison operators
data CompareOp
    = Greater            -- >
    | Less               -- <
    | Equals             -- ==
    deriving (Eq)

-- Horoscope conditions
data Condition
    = IsElement Var Planet Element                 -- celine.sun is air
    | InSign Var Planet Sign                       -- celine.moon in Cancer
    | Same Property Var Planet Var Planet          -- celine.sun same element as jorge.sun
    | Compare Expr CompareOp Expr                  -- score > 4
    | And Condition Condition
    | Or Condition Condition
    | Not Condition
    deriving (Eq)

-- One piece of a say statement
data SayPart
    = Text String        -- "some text"
    | Value Var          -- score  (or a loop variable like friend)
    deriving (Eq)

-- Program statements, one constructor each.
-- A block is a list [Stmt], so blocks can hold any statement.
data Stmt
    = ChartDeclaration Var [Placement]             -- chart celine { ... }
    | UpdateChart Var [Placement]                  -- update celine { ... }
    | Let Var Expr                                 -- let score = 0
    | LetSign Sign Var Expr                        -- let Aries.luck = 3
    | WhenRule Condition [Stmt]                    -- when c => ... end
    | WhenOtherwise Condition [Stmt] [Stmt]        -- when c => ... otherwise => ... end
    | ForEach Var [Var] [Stmt]                     -- for each friend in a, b => ... end
    | Add Expr Var                                 -- add 3 to score
    | Subtract Expr Var                            -- subtract 1 from score
    | Say [SayPart]                                -- say friend " scores " score
    | Print Var                                    -- print score
    deriving (Eq)

-- SHOW INSTANCES: print the AST back in StarScript syntax.

instance Show Planet where
    show Sun = "sun"
    show Moon = "moon"
    show Rising = "rising"

instance Show Element where
    show Fire = "fire"
    show Earth = "earth"
    show Air = "air"
    show Water = "water"

instance Show Property where
    show SameElement = "element"
    show SameSign = "sign"

instance Show Expr where
    show (Num n) = show n
    show (Var x) = x
    show (Plus e1 e2) = show e1 ++ " + " ++ show e2
    show (Minus e1 e2) = show e1 ++ " - " ++ show e2
    show (SignValue sign prop) = show sign ++ "." ++ prop
    show (PlacementValue name planet prop) =
        name ++ "." ++ show planet ++ "." ++ prop

instance Show CompareOp where
    show Greater = ">"
    show Less = "<"
    show Equals = "=="

instance Show Condition where
    show c = showCond 0 c

-- level = what c sits inside (0 nothing, 1 or, 2 and, 3 not).
-- Parentheses are added only when needed to keep the meaning.
showCond :: Int -> Condition -> String
showCond level (Or c1 c2) =
    addParens (level > 1) (showCond 1 c1 ++ " or " ++ showCond 2 c2)
showCond level (And c1 c2) =
    addParens (level > 2) (showCond 2 c1 ++ " and " ++ showCond 3 c2)
showCond level (Not c) =
    addParens (level > 3) ("not " ++ showCond 3 c)
showCond _ (IsElement name planet element) =
    name ++ "." ++ show planet ++ " is " ++ show element
showCond _ (InSign name planet sign) =
    name ++ "." ++ show planet ++ " in " ++ show sign
showCond _ (Same prop name1 planet1 name2 planet2) =
    name1 ++ "." ++ show planet1 ++ " same " ++ show prop
    ++ " as " ++ name2 ++ "." ++ show planet2
showCond _ (Compare e1 op e2) =
    show e1 ++ " " ++ show op ++ " " ++ show e2

addParens :: Bool -> String -> String
addParens True s = "(" ++ s ++ ")"
addParens False s = s

-- \" puts a quotation mark inside a string.
instance Show SayPart where
    show (Text s) = "\"" ++ s ++ "\""
    show (Value x) = x

instance Show Stmt where
    show s = showStmt 0 s

-- depth = how many blocks deep (4 spaces each); blocks use depth + 1.
showStmt :: Int -> Stmt -> String
showStmt depth (ChartDeclaration name ps) =
    indent depth ++ "chart " ++ name ++ " {\n"
    ++ intercalate ",\n" (map (printPlacement (depth + 1)) ps)
    ++ "\n" ++ indent depth ++ "}"
showStmt depth (UpdateChart name ps) =
    indent depth ++ "update " ++ name ++ " {\n"
    ++ intercalate ",\n" (map (printPlacement (depth + 1)) ps)
    ++ "\n" ++ indent depth ++ "}"
showStmt depth (Let x e) =
    indent depth ++ "let " ++ x ++ " = " ++ show e
showStmt depth (LetSign sign prop e) =
    indent depth ++ "let " ++ show sign ++ "." ++ prop ++ " = " ++ show e
showStmt depth (WhenRule c body) =
    indent depth ++ "when " ++ show c ++ " =>\n"
    ++ showBlock (depth + 1) body ++ "\n"
    ++ indent depth ++ "end"
showStmt depth (WhenOtherwise c body1 body2) =
    indent depth ++ "when " ++ show c ++ " =>\n"
    ++ showBlock (depth + 1) body1 ++ "\n"
    ++ indent depth ++ "otherwise =>\n"
    ++ showBlock (depth + 1) body2 ++ "\n"
    ++ indent depth ++ "end"
showStmt depth (ForEach x names body) =
    indent depth ++ "for each " ++ x ++ " in " ++ intercalate ", " names ++ " =>\n"
    ++ showBlock (depth + 1) body ++ "\n"
    ++ indent depth ++ "end"
showStmt depth (Add e x) =
    indent depth ++ "add " ++ show e ++ " to " ++ x
showStmt depth (Subtract e x) =
    indent depth ++ "subtract " ++ show e ++ " from " ++ x
-- unwords joins strings with spaces.
showStmt depth (Say parts) =
    indent depth ++ "say " ++ unwords (map show parts)
showStmt depth (Print x) =
    indent depth ++ "print " ++ x


-- HELPER FUNCTIONS

-- replicate 8 ' ' = 8 spaces.
indent :: Int -> String
indent depth = replicate (4 * depth) ' '

-- Show each statement (map), then join them with newlines (intercalate).
showBlock :: Int -> [Stmt] -> String
showBlock depth stmts = intercalate "\n" (map (showStmt depth) stmts)

printPlacement :: Int -> Placement -> String
printPlacement depth (planet, sign) =
    indent depth ++ show planet ++ " in " ++ show sign

-- Print a program; IO () because putStrLn prints to the screen.
printProgram :: Program -> IO ()
printProgram p =
    putStrLn (intercalate "\n\n" (map show p))
