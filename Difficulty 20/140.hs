{-
Consider the infinite polynomial series

    A_G(x) = xG_1 + x^2G_2 + x^3G_3 + ...

where G_k is the kth term of the second order recurrence relation

    G_k = G_{k-1} + G_{k-2},
    G_1 = 1 and G_2 = 4,

that is, 1, 4, 5, 9, 14, 23, ...

We shall call A_G(x) a golden nugget if x is rational.

Find the sum of the first thirty golden nuggets.
-}

import Data.List (sort)

type Pair = (Integer, Integer)

nextPair :: Pair -> Pair
nextPair (y, m) =
    (161 * y + 360 * m, 72 * y + 161 * m)

toNugget :: Pair -> Integer
toNugget (y, _) = (y - 7) `div` 5

seeds :: [Pair]
seeds =
    [ (17, 7)
    , (32, 14)
    , (112, 50)
    , (217, 97)
    , (767, 343)
    , (1487, 665)
    ]

main :: IO ()
main = do
    let candidates =
            sort
            . map toNugget
            . concatMap (take 10 . iterate nextPair)
            $ seeds

        firstThirty = take 30 candidates
        answer = sum firstThirty

    print answer