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

-- Sign values: any sign can store any number of named values,
--   e.g.  let Aries.luck = 3
-- Reading one that was never set gives 0.
--   Aries.luck          the value stored for Aries
--   celine.sun.luck     look up Celine's sun sign, then that sign's luck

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
Every rule and loop ends with "end", so it is always clear
where a block stops (this avoids the "dangling else" problem).

-}

-- ABSTRACT SYNTAX TREE (AST)

-- type gives an existing type a new name (no new constructors).
-- A program is just a list of statements; this replaces the
-- recursive <program> rule in the grammar.
type Program = [Stmt]

-- Names of charts, variables and loop variables are Strings.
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
    deriving (Eq, Show)   -- sign names are already spelled the same as in the language

-- Four astrological elements
data Element
    = Fire
    | Earth
    | Air
    | Water
    deriving (Eq)

-- A planetary placement is just a pair: (Sun, Gemini) = "sun in Gemini"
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

-- Program statements: one constructor per kind of statement.
-- A block (<block> in the grammar) is just a list [Stmt], so a block
-- can contain any statement, including another when or loop.
-- The two kinds of when match the two alternatives of <rule>.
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

-- SHOW INSTANCES
--
-- These print the AST back in StarScript syntax (the pretty printer).
-- Each one is "the grammar in reverse": print the keywords back around
-- the stored values. Planet and Element need lowercase words, so they
-- get custom instances. Sign uses the derived Show above because its
-- constructor names are already spelled the same as in the language.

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

-- Expressions: "Plus" prints back as "+", etc.
-- show on an Int turns 3 into "3".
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

-- showCond level c prints condition c.
-- level says what c is sitting inside of:
--   0 = nothing, 1 = an "or", 2 = an "and", 3 = a "not"
-- Parentheses are added only when they are needed to keep the meaning.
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

-- \" is a quotation mark inside a Haskell string,
-- so text parts print with quotes around them.
instance Show SayPart where
    show (Text s) = "\"" ++ s ++ "\""
    show (Value x) = x

instance Show Stmt where
    show s = showStmt 0 s

-- showStmt depth s prints statement s.
-- depth says how many blocks deep s is, so it can be indented
-- (4 spaces per level). When a statement prints its block, it calls
-- showBlock with depth + 1, so nested code moves further right.
-- \n is a newline.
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
-- unwords joins a list of strings with spaces: ["a","b"] -> "a b"
showStmt depth (Say parts) =
    indent depth ++ "say " ++ unwords (map show parts)
showStmt depth (Print x) =
    indent depth ++ "print " ++ x


-- HELPER FUNCTIONS

-- replicate n x makes a list of n copies of x.
-- A list of characters is a String, so replicate 8 ' ' is 8 spaces.
indent :: Int -> String
indent depth = replicate (4 * depth) ' '

-- Print every statement in a block, one per line.
--   map (showStmt depth) stmts   turns each statement into a string
--   intercalate "\n"             joins them with newlines between
--                                (none after the last one)
showBlock :: Int -> [Stmt] -> String
showBlock depth stmts = intercalate "\n" (map (showStmt depth) stmts)

-- (planet, sign) takes the pair apart into its two pieces.
printPlacement :: Int -> Placement -> String
printPlacement depth (planet, sign) =
    indent depth ++ show planet ++ " in " ++ show sign

-- Print a whole program with a blank line between statements.
-- The type is IO () because putStrLn actually prints to the screen
-- (an action), instead of returning a String like the functions above.
printProgram :: Program -> IO ()
printProgram p =
    putStrLn (intercalate "\n\n" (map show p))
