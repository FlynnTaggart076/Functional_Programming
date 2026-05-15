{-
A 4 x 4 grid is filled with digits d, 0 <= d <= 9.

In how many ways can you fill a 4 x 4 grid with the digits d,
0 <= d <= 9, so that each row, each column, and both diagonals
have the same sum?
-}

import qualified Data.IntMap.Strict as IM

type Row = (Int, Int, Int, Int)

digits :: [Int]
digits = [0..9]

allRows :: [Row]
allRows =
    [ (a, b, c, d)
    | a <- digits
    , b <- digits
    , c <- digits
    , d <- digits
    ]

rowSum :: Row -> Int
rowSum (a, b, c, d) = a + b + c + d

rowsBySum :: [[Row]]
rowsBySum =
    [ [r | r <- allRows, rowSum r == s]
    | s <- [0..36]
    ]

key :: Int -> Int -> Int
key x y = (x + 9) * 19 + (y + 9)

insideDigit :: Int -> Bool
insideDigit x = 0 <= x && x <= 9

insideDiff :: Int -> Bool
insideDiff x = -9 <= x && x <= 9

buildMap :: [Row] -> IM.IntMap [Row]
buildMap rows =
    IM.fromListWith (++)
        [ (key (c - d) (b - a), [r])
        | r@(a, b, c, d) <- rows
        ]

countPair :: Int -> IM.IntMap [Row] -> Row -> Row -> Int
countPair s mp (a, b, c, d) (e, f, g, h)
    | not (insideDiff need1 && insideDiff need2) = 0
    | otherwise =
        length
            [ ()
            | (i, j, k, l) <- candidates
            , insideDigit (s - a - e - i)
            , insideDigit (s - b - f - j)
            , insideDigit (s - c - g - k)
            , insideDigit (s - d - h - l)
            ]
  where
    need1 = d + h - a - f
    need2 = a + e - d - g
    candidates = IM.findWithDefault [] (key need1 need2) mp

countForSum :: Int -> [Row] -> Int
countForSum s rows =
    let mp = buildMap rows
    in sum
        [ countPair s mp r1 r2
        | r1 <- rows
        , r2 <- rows
        ]

main :: IO ()
main = do
    let answer =
            sum
                [ countForSum s rows
                | (s, rows) <- zip [0..36] rowsBySum
                ]

    print answer