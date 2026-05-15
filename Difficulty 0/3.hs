{-
The prime factors of 13195 are 5, 7, 13 and 29.

What is the largest prime factor of the number 600851475143?
-}

n :: Integer
n = 600851475143

largestPrimeFactor :: Integer -> Integer
largestPrimeFactor x = go x 2 1
  where
    go num divisor best
        | num == 1 = best
        | divisor * divisor > num = max best num
        | num `mod` divisor == 0 =
            go (removeFactor num divisor) (nextDivisor divisor) divisor
        | otherwise =
            go num (nextDivisor divisor) best

    removeFactor num divisor
        | num `mod` divisor == 0 = removeFactor (num `div` divisor) divisor
        | otherwise = num

    nextDivisor 2 = 3
    nextDivisor d = d + 2

main :: IO ()
main = print (largestPrimeFactor n)