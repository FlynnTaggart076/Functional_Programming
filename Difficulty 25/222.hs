{-
What is the length of the shortest pipe, of internal radius 50 mm,
that can fully contain 21 balls of radii 30 mm, 31 mm, ..., 50 mm?

Give your answer in micrometres (10^-6 m) rounded to the nearest integer.
-}

import Data.Bits (shiftL, testBit)
import Data.List (minimumBy)
import Data.Ord (comparing)

radii :: [Int]
radii = [31..50]

gap :: Int -> Int -> Double
gap a b =
    sqrt (fromIntegral (200 * (a + b) - 10000))

pipeLength :: [Int] -> Double
pipeLength xs =
    fromIntegral (head xs + last xs) + sum (zipWith gap xs (tail xs))

candidate :: Int -> [Int]
candidate mask =
    let left  = [r | (i, r) <- zip [0..] radii, testBit mask i]
        right = [r | (i, r) <- zip [0..] radii, not (testBit mask i)]
    in reverse left ++ [30] ++ right

main :: IO ()
main = do
    let maxMask = (1 :: Int) `shiftL` length radii
        variants = [candidate mask | mask <- [0 .. maxMask - 1]]
        bestOrder = minimumBy (comparing pipeLength) variants
        bestLengthMm = pipeLength bestOrder
        answer = round (bestLengthMm * 1000) :: Integer

    print answer