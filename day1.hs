module Main where

import Data.IntMap
import Data.IntMap qualified as M
import Data.List (sortOn)
import Data.Ord
import Control.Arrow ((&&&))

parse :: String -> [Int]
parse = fmap read . lines

part1 = product . fmap fst . take 3 . sortOn (Down . snd) . M.toList . M.fromListWith (+) . fmap (,1)
part2 = product . fmap fst . take 3 . sortOn snd . M.toList . M.fromListWith (+) . fmap (,1)

main :: IO ()
main = getContents >>= print . (part1 &&& part2) . parse
