{-# LANGUAGE OverloadedStrings #-}

module Main where

import Control.Monad
import Data.List
import Data.Maybe (mapMaybe)
import Data.Text qualified as T
import Data.Text.IO qualified as TIO
import Control.Arrow ((&&&))

getPattern w = msum $ pattern w <$> [1 ..]

pattern w l = verify (T.unpack $ T.replicate l "?") chunks *> Just l
 where
  chunks = T.unpack <$> T.chunksOf l w

verify pat [] = Just pat
verify pat (w : wx) = do
  pat' <- merge pat w -- ++ repeat '?' -- Need to add ????.... to view actual pattern at the end
  verify pat' wx

merge = zipWithM matches

matches a b = case (a, b) of
  ('?', b) -> Just b
  (a, '?') -> Just a
  (a, b) -> if a == b then Just a else Nothing

part1 = sum . mapMaybe getPattern
part2 = getPattern . T.concat

main :: IO ()
main = TIO.getContents >>= print . (part1 &&& part2) . T.lines
