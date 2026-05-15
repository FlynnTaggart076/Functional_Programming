{-
A segment is uniquely defined by its two endpoints.

A true intersection point of two segments L1 and L2 is a common point T
such that T is the only common point of L1 and L2, and T is an interior
point of both segments.

Generate 5000 line segments using the Blum Blum Shub pseudo-random
number generator:

    s0 = 290797
    s(n+1) = s(n) * s(n) mod 50515093
    t(n) = s(n) mod 500

Each segment is created from four consecutive numbers:
    (t1, t2) to (t3, t4)

How many distinct true intersection points are found among the
5000 line segments?
-}

import Data.List (foldl')
import Data.Ratio ((%))
import qualified Data.Set as S

type Point = (Int, Int)
type Segment = (Point, Point)
type RPoint = (Rational, Rational)

modulus :: Int
modulus = 50515093

nextS :: Int -> Int
nextS s = (s * s) `mod` modulus

numbers :: [Int]
numbers =
    map (`mod` 500) $
    tail $
    iterate nextS 290797

makeSegments :: [Int] -> [Segment]
makeSegments (x1:y1:x2:y2:rest) =
    ((x1, y1), (x2, y2)) : makeSegments rest
makeSegments _ = []

segments :: [Segment]
segments = take 5000 (makeSegments numbers)

cross :: Point -> Point -> Point -> Int
cross (ax, ay) (bx, by) (cx, cy) =
    (bx - ax) * (cy - ay) - (by - ay) * (cx - ax)

isTrueIntersection :: Segment -> Segment -> Bool
isTrueIntersection (a, b) (c, d) =
    o1 * o2 < 0 && o3 * o4 < 0
  where
    o1 = cross a b c
    o2 = cross a b d
    o3 = cross c d a
    o4 = cross c d b

intersectionPoint :: Segment -> Segment -> RPoint
intersectionPoint ((x1, y1), (x2, y2)) ((x3, y3), (x4, y4)) =
    (x, y)
  where
    rx = x2 - x1
    ry = y2 - y1
    sx = x4 - x3
    sy = y4 - y3

    qpx = x3 - x1
    qpy = y3 - y1

    den = rx * sy - ry * sx
    num = qpx * sy - qpy * sx

    x =
        toInteger (x1 * den + rx * num) %
        toInteger den

    y =
        toInteger (y1 * den + ry * num) %
        toInteger den

addIntersections :: S.Set RPoint -> [Segment] -> Segment -> S.Set RPoint
addIntersections acc previous current =
    foldl' addOne acc previous
  where
    addOne st other
        | isTrueIntersection current other =
            S.insert (intersectionPoint current other) st
        | otherwise =
            st

solve :: [Segment] -> Int
solve =
    S.size . snd . foldl' step ([], S.empty)
  where
    step (previous, points) current =
        let points' = addIntersections points previous current
        in (current : previous, points')

main :: IO ()
main = print (solve segments)