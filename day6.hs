module Main where

import Control.Arrow
import Control.Monad
import Data.Char (isDigit)
import Data.IntMap.Strict (IntMap)
import Data.IntMap.Strict qualified as M
import Data.Set qualified as S
import Data.Text qualified as T
import Data.Text.IO qualified as TIO

type Adj = IntMap (S.Set Int)

parse :: T.Text -> Adj
parse =
    M.fromListWith (<>)
        . ( (fmap (second S.fromList) . extendPairs . toPair . fmap (read . T.unpack) . T.split (not . isDigit))
                <=< T.lines
          )
  where
    toPair (a : ax) = (a, ax)
    toPair _ = undefined

    extendPairs p@(a, l) = p : ((,[a]) <$> l)

part1 l = bfs (S.fromList $ findCorners l) l S.empty

findCorners :: Adj -> [Int]
findCorners = M.keys . M.filter ((== 2) . S.size)

bfs cur adj seen
    | S.null next = cur
    | otherwise = bfs next adj $ seen <> cur
  where
    next = foldl' (\s -> S.union s . neighbors) S.empty cur
    neighbors p = M.findWithDefault S.empty p adj `S.difference` seen

main = TIO.getContents >>= print . part1 . parse
