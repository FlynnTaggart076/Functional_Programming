{-
A k-input binary truth table is a map from k input bits
(binary digits, 0 [false] or 1 [true]) to 1 output bit.

How many 6-input binary truth tables, tau, satisfy the formula

    tau(a, b, c, d, e, f)
    AND
    tau(b, c, d, e, f, a XOR (b AND c)) = 0

for all 6-bit inputs (a, b, c, d, e, f)?
-}

import Data.Bits ((.&.), xor)
import qualified Data.IntSet as IS

nextState :: Int -> Int
nextState n =
    encode b c d e f g
  where
    a = bitAt 5
    b = bitAt 4
    c = bitAt 3
    d = bitAt 2
    e = bitAt 1
    f = bitAt 0

    g = a `xor` (b .&. c)

    bitAt k = (n `div` (2 ^ k)) `mod` 2

encode :: Int -> Int -> Int -> Int -> Int -> Int -> Int
encode a b c d e f =
    a * 32 + b * 16 + c * 8 + d * 4 + e * 2 + f

cycleLengths :: [Int]
cycleLengths = go 0 IS.empty []
  where
    go x visited lengths
        | x == 64 = lengths
        | x `IS.member` visited = go (x + 1) visited lengths
        | otherwise =
            let cyc = takeCycle x
                visited' = foldr IS.insert visited cyc
            in go (x + 1) visited' (length cyc : lengths)

    takeCycle start = walk start []
      where
        walk x acc
            | x == start && not (null acc) = reverse acc
            | otherwise = walk (nextState x) (x : acc)

fib :: Int -> Integer
fib n = fibs !! n
  where
    fibs = 0 : 1 : zipWith (+) fibs (tail fibs)

cycleWays :: Int -> Integer
cycleWays n =
    fib (n - 1) + fib (n + 1)

main :: IO ()
main = do
    let answer = product (map cycleWays cycleLengths)
    print answer