module Main where

import Data.List

parse = fmap (elemIndices '#') . lines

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

main :: IO ()
main = getContents >>= print . part1 . parse
