{-# LANGUAGE OverloadedStrings #-}

module Main where

import Control.Arrow
import Control.Monad
import Data.List
import Data.Maybe
import Data.Text qualified as T
import Data.Text.IO qualified as TIO

findPatternLength w = find (pattern w) [1 ..]

pattern w l = isJust $ foldM (zipWithM merge) (T.unpack $ T.replicate l "?") chunks
 where
  chunks = T.unpack <$> T.chunksOf l w

  merge a b
    | a == b = Just a
    | a == '?' = Just b
    | b == '?' = Just a
    | otherwise = Nothing

part1 = fmap sum . mapM findPatternLength
part2 = findPatternLength . T.concat

main :: IO ()
main = TIO.getContents >>= print . (part1 &&& part2) . T.lines
