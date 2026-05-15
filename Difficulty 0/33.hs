{-
The fraction 49/98 is a curious fraction, as an inexperienced mathematician
in attempting to simplify it may incorrectly believe that 49/98 = 4/8, which
is correct, is obtained by cancelling the 9s.

We shall consider fractions like, 30/50 = 3/5, to be trivial examples.

There are exactly four non-trivial examples of this type of fraction, less than
one in value, and containing two digits in the numerator and denominator.

If the product of these four fractions is given in its lowest common terms,
find the value of the denominator.
-}

main :: IO ()
main = print $ denom `div` gcd numer denom
  where
    fracs = [(n, d) | n <- [10..99], d <- [n+1..99], curious n d]
    numer = product $ map fst fracs
    denom = product $ map snd fracs

curious :: Int -> Int -> Bool
curious n d = any id
    [ nb == da && nb /= 0 && na * d == n * db
    , nb == db && nb /= 0 && na * d == n * da
    , na == da && na /= 0 && nb * d == n * db
    , na == db && na /= 0 && nb * d == n * da
    ]
  where
    na = n `div` 10; nb = n `mod` 10
    da = d `div` 10; db = d `mod` 10
