module Main where
import Syntax
import Eval

-- PROGRAM 1: COMPATIBILITY SCORE
-- Shows: stored score, same element as, otherwise, update, sign values.
-- Score: air sun + fire sun = 2; after the update the moons match = 4.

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

-- Charts defined once and reused in both programs.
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

    -- 5 (Aquarius) + 4 (Leo) + 3 (Taurus) + 0 (Pisces, never set) = 12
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
-- Shows: a loop over charts, a score reset per friend, subtract, say with values.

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

-- Scoring: +3 same sun element, +2 same moon element, +1 same rising or air rising, -1 earth sun.
-- Jorge 0, Maya 4, Alex 1; best keeps the highest (4) across the loop.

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

-- Print a program, then run it and print each output line (mapM_).
runProgram :: String -> Program -> IO ()
runProgram title p = do
    putStrLn title
    putStrLn (replicate (length title) '-')
    printProgram p
    putStrLn "\n>>> Running it:"
    mapM_ putStrLn (run p)
    putStrLn ""

-- Print and run both programs.
main :: IO ()
main = do
    runProgram "PROGRAM 1: COMPATIBILITY SCORE" p1
    runProgram "PROGRAM 2: FRIEND GROUP RANKING" p2
