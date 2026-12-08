module Main where
import Syntax
import Eval

-- PROGRAM 1: COMPATIBILITY SCORE
-- Features: two charts, a stored score, "same element as",
--           "otherwise", "and", comparing numbers, print,
--           updating a chart and re-checking it,
--           sign values (let Aquarius.luck = 5, celine.sun.luck)
--
-- Score: suns don't match (air vs fire) -> 0
--        moons don't match (Virgo earth vs Scorpio water) -> 0
--        Celine's sun is air and Jorge's is fire -> +2   (score = 2)
--        2 > 4 is false -> "it takes some work"
--        after the update Jorge's moon is Taurus (earth), the same
--        element as Celine's Virgo moon -> +2            (score = 4)

{-

chart celine {
    sun in Aquarius,
    moon in Virgo,
    rising in Pisces
}

chart jorge {
    sun in Leo,
    moon in Scorpio,
    rising in Taurus
}

let score = 0

when celine.sun same element as jorge.sun =>
    add 3 to score
    say "Your suns get along."
otherwise =>
    say "Your suns see the world differently."
end

when celine.moon same element as jorge.moon =>
    add 2 to score
    say "Your moons understand each other."
end

when celine.sun is air and jorge.sun is fire =>
    add 2 to score
    say "Air feeds fire: lots of energy together."
end

when score > 4 =>
    say "Verdict: great match!"
otherwise =>
    say "Verdict: it takes some work."
end

print score

update jorge {
    moon in Taurus,
    rising in Gemini
}

when celine.moon same element as jorge.moon =>
    add 2 to score
    say "Jorge's corrected chart: now your moons understand each other!"
otherwise =>
    say "Your moons still don't match."
end

print score

let Aquarius.luck = 5

let Leo.luck = 4

let Taurus.luck = 3

let luck = celine.sun.luck + jorge.sun.luck + jorge.moon.luck + celine.rising.luck

when luck > 10 =>
    say "Lucky day: plan something together!"
end

when celine.sun.luck > Leo.luck =>
    say "Celine is the luckier one today."
end

print luck

-}

-- The four charts are defined once here and reused in both programs.
-- Each one is a ChartDeclaration: a name plus a list of (planet, sign) pairs.
celine, jorge, maya, alex :: Stmt
celine = ChartDeclaration "celine" [(Sun, Aquarius), (Moon, Virgo), (Rising, Pisces)]
jorge  = ChartDeclaration "jorge"  [(Sun, Leo), (Moon, Scorpio), (Rising, Taurus)]
maya   = ChartDeclaration "maya"   [(Sun, Aquarius), (Moon, Pisces), (Rising, Gemini)]
alex   = ChartDeclaration "alex"   [(Sun, Capricorn), (Moon, Virgo), (Rising, Aries)]

p1 :: Program
p1 =
    [ celine
    , jorge

    , Let "score" (Num 0)

    , WhenOtherwise
        (Same SameElement "celine" Sun "jorge" Sun)
        [ Add (Num 3) "score"
        , Say [Text "Your suns get along."]
        ]
        [ Say [Text "Your suns see the world differently."] ]

    , WhenRule
        (Same SameElement "celine" Moon "jorge" Moon)
        [ Add (Num 2) "score"
        , Say [Text "Your moons understand each other."]
        ]

    , WhenRule
        (And (IsElement "celine" Sun Air) (IsElement "jorge" Sun Fire))
        [ Add (Num 2) "score"
        , Say [Text "Air feeds fire: lots of energy together."]
        ]

    , WhenOtherwise
        (Compare (Var "score") Greater (Num 4))
        [ Say [Text "Verdict: great match!"] ]
        [ Say [Text "Verdict: it takes some work."] ]

    , Print "score"

    , UpdateChart "jorge" [(Moon, Taurus), (Rising, Gemini)]

    , WhenOtherwise
        (Same SameElement "celine" Moon "jorge" Moon)
        [ Add (Num 2) "score"
        , Say [Text "Jorge's corrected chart: now your moons understand each other!"]
        ]
        [ Say [Text "Your moons still don't match."] ]

    , Print "score"

    -- Sign values. Pisces.luck is never set, so celine.rising.luck is 0:
    --   Aquarius (5) + Leo (4) + Taurus (3, Jorge's updated moon) + Pisces (0) = 12
    , LetSign Aquarius "luck" (Num 5)
    , LetSign Leo "luck" (Num 4)
    , LetSign Taurus "luck" (Num 3)

    , Let "luck"
        (Plus (Plus (Plus (PlacementValue "celine" Sun "luck")
                          (PlacementValue "jorge" Sun "luck"))
                    (PlacementValue "jorge" Moon "luck"))
              (PlacementValue "celine" Rising "luck"))

    , WhenRule
        (Compare (Var "luck") Greater (Num 10))
        [ Say [Text "Lucky day: plan something together!"] ]

    , WhenRule
        (Compare (PlacementValue "celine" Sun "luck") Greater (SignValue Leo "luck"))
        [ Say [Text "Celine is the luckier one today."] ]

    , Print "luck"
    ]

-- PROGRAM 2: FRIEND GROUP RANKING
-- Features: four charts, a loop over charts, a score that resets
--           for each friend, "same sign as", "or", subtract,
--           say with stored values, keeping track of the best score

{-

chart celine {
    sun in Aquarius,
    moon in Virgo,
    rising in Pisces
}

chart jorge {
    sun in Leo,
    moon in Scorpio,
    rising in Taurus
}

chart maya {
    sun in Aquarius,
    moon in Pisces,
    rising in Gemini
}

chart alex {
    sun in Capricorn,
    moon in Virgo,
    rising in Aries
}

let best = 0

for each friend in jorge, maya, alex =>
    let score = 0
    when celine.sun same element as friend.sun =>
        add 3 to score
    end
    when celine.moon same element as friend.moon =>
        add 2 to score
    end
    when celine.rising same sign as friend.rising or friend.rising is air =>
        add 1 to score
    end
    when friend.sun is earth =>
        subtract 1 from score
    end
    say friend " scores " score
    when score > best =>
        let best = score
    end
end

say "Best score in the group: " best

-}

-- HOW THE SCORING IN PROGRAM 2 WORKS
--
-- Each friend gets a compatibility score with Celine.
-- "let score = 0" is INSIDE the loop, so score resets for each friend.
-- "let best = 0" is OUTSIDE the loop, so best keeps its value across
-- every pass and ends up holding the highest score.
--
-- Points (Celine: sun Aquarius = air, moon Virgo = earth, rising Pisces):
--   +3  friend's sun has the same element as Celine's sun (air)
--   +2  friend's moon has the same element as Celine's moon (earth)
--   +1  friend's rising is the same sign as Celine's (Pisces)
--       OR friend's rising is air
--   -1  friend's sun is earth
--   (The sun is worth the most because it's the main sign.)
--
-- Jorge (sun Leo, moon Scorpio, rising Taurus):
--   Leo is fire, not air        ->  0
--   Scorpio is water, not earth ->  0
--   Taurus: not Pisces, not air ->  0
--   sun isn't earth             ->  0      score = 0
--
-- Maya (sun Aquarius, moon Pisces, rising Gemini):
--   Aquarius is air             -> +3
--   Pisces is water, not earth  ->  0
--   Gemini is air               -> +1
--   sun isn't earth             ->  0      score = 4
--
-- Alex (sun Capricorn, moon Virgo, rising Aries):
--   Capricorn is earth          ->  0
--   Virgo is earth              -> +2
--   Aries: not Pisces, fire     ->  0
--   sun IS earth                -> -1      score = 1
--
-- Keeping the best score ("when score > best => let best = score"):
--   start:  best = 0
--   Jorge:  0 > 0   no  -> best stays 0
--   Maya:   4 > 0   yes -> best = 4
--   Alex:   1 > 4   no  -> best stays 4
--   Output: "Best score in the group: 4"
--
-- Limitation: best only stores the number 4, not the name maya,
-- because variables in this language can only hold numbers.

p2 :: Program
p2 =
    [ celine
    , jorge
    , maya
    , alex

    , Let "best" (Num 0)

    , ForEach "friend" ["jorge", "maya", "alex"]
        [ Let "score" (Num 0)
        , WhenRule
            (Same SameElement "celine" Sun "friend" Sun)
            [ Add (Num 3) "score" ]
        , WhenRule
            (Same SameElement "celine" Moon "friend" Moon)
            [ Add (Num 2) "score" ]
        , WhenRule
            (Or (Same SameSign "celine" Rising "friend" Rising)
                (IsElement "friend" Rising Air))
            [ Add (Num 1) "score" ]
        , WhenRule
            (IsElement "friend" Sun Earth)
            [ Subtract (Num 1) "score" ]
        , Say [Value "friend", Text " scores ", Value "score"]
        , WhenRule
            (Compare (Var "score") Greater (Var "best"))
            [ Let "best" (Var "score") ]
        ]

    , Say [Text "Best score in the group: ", Value "best"]
    ]


-- MAIN

-- Show a program and then run it.
--   printProgram p      prints the program using our Show instances
--                       (the output should match the text in the comments)
--   run p               runs it with the evaluator and returns its output lines
--   mapM_ putStrLn ...  prints every one of those lines
--                       (mapM_ is like map, but for IO actions)
--   replicate ... '-'   makes an underline as long as the title
runProgram :: String -> Program -> IO ()
runProgram title p = do
    putStrLn title
    putStrLn (replicate (length title) '-')
    printProgram p
    putStrLn "\n>>> Running it:"
    mapM_ putStrLn (run p)
    putStrLn ""

-- main: print and run both example programs.
-- do lets us list several IO actions, run one after another.
main :: IO ()
main = do
    runProgram "PROGRAM 1: COMPATIBILITY SCORE" p1
    runProgram "PROGRAM 2: FRIEND GROUP RANKING" p2
