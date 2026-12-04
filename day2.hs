module Main where

import Control.Arrow ((&&&))
import Data.List
import Data.Maybe
import Data.Ord

order = "roygbv"

start = 0
len = length order

toN c
   | order !! start == c = Just len
   | otherwise = elemIndex c order

parse :: String -> [Int]
parse = mapMaybe toN

next cur target
    | d <= 0 = cur + d + len
    | otherwise = cur + d
  where
    d = target - (cur `mod` len)

part1 = foldl' next start
part2 = part1 . sortBy (comparing Down)

main :: IO ()
main = getContents >>= print . (part1 &&& part2) . parse
