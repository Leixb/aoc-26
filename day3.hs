module Main where

import Control.Arrow
import Data.List
import Data.Set qualified as S

parse = fmap (elemIndices '#') . lines

parse2coords :: [[Int]] -> [(Int, Int)]
parse2coords = concat . zipWith (\i -> fmap (i,)) [0 ..]

pairs l = [(a, b) | a <- l, b <- l, a < b]

-- process [] = []
-- process [a] = []
-- process (a : ax) = process ax ++ concatMap (filter (\((a, b), d) -> b - a == d + 1) . (\p -> (p,) <$> findIndices (p `elem`) ax)) a

process [] = 0
process [a] = 0
process (a : ax) =
    process ax
        + length
            ( concatMap
                (filter (\((a, b), d) -> b - a == d + 1) . (\p -> (p,) <$> findIndices (p `elem`) ax))
                a
            )

part1 = process . fmap pairs

project (ax, ay) (bx, by) = ((ax - dy, ay + dx), (bx - dy, by + dx))
  where
    dx = bx - ax
    dy = by - ay

part2 i = (`div` 2) . length $ filter (uncurry hasMatchingVertices) p
  where
    p = pairs coords
    coords = parse2coords i
    hasMatchingVertices a b = c `S.member` coordSet && d `S.member` coordSet
      where
        (c, d) = project a b
    coordSet = S.fromAscList coords

main :: IO ()
main = getContents >>= print . (part1 &&& part2) . parse
