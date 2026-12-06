module Main where

import Control.Arrow
import Control.Monad
import Control.Monad.RWS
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
        . ( (fmap (second S.fromList) . extendPairs . fmap (read . T.unpack) . T.split (not . isDigit))
                <=< T.lines
          )
  where
    extendPairs (a : ax) = (a, ax) : ((,[a]) <$> ax)

-- part1 l = bfs l (S.fromList $ findCorners l) S.empty
part1 l = fst $ evalRWS (bfs' (S.fromList $ findCorners l)) l (0, S.empty)

findCorners :: Adj -> [Int]
findCorners = M.keys . M.filter ((== 2) . S.size)

findBorder :: Adj -> Adj
findBorder = M.filter ((<= 3) . S.size)

bfs adj stopFn cur seen
    | stopFn next = cur
    | otherwise = bfs adj stopFn next $ seen <> cur
  where
    next = foldl' (\s -> S.union s . neighbors) S.empty cur
    neighbors p = M.findWithDefault S.empty p adj `S.difference` seen

bfs' :: S.Set Int -> RWS Adj [(Int, Int)] (Int, S.Set Int) (S.Set Int)
bfs' cur = do
    adj <- ask
    (depth, seen) <- get
    modify ((+ 1) *** (<> cur))

    let neighbors p = M.findWithDefault S.empty p adj `S.difference` seen
    let next = foldl' (\s -> S.union s . neighbors) S.empty cur

    mapM_ (\n -> tell [(n, depth)]) $ S.toList cur

    if S.null next
        then
            return cur
        else bfs' next

-- Remove connections to "sink nodes" (i.e. nodes without outgoing edges)
trimAdj l = M.map (`S.intersection` keys) l
  where
    keys = S.fromList $ M.keys l

getEdges c l = mkEdges $ tail $ take 6 $ splitList' c l
  where
    mkEdges [[c1], e1, [c2], e2, [c3]] = (c1 : e1 ++ [c2], c2 : e2 ++ [c3])
    splitList' corners [] = []
    splitList' corners l = a : [c] : splitList' corners rest
      where
        -- NOTE: this is partial, but we don't care since we only take until the third corner
        (a, c : rest) = break (`elem` corners) l

-- TODO: part2 requires solving a system of equations with the output
part2 adj = [(x, M.findWithDefault [] x coords) | x <- 2026 : [1 .. 3]]
  where
    corners = findCorners adj
    borderAdj = trimAdj $ findBorder adj

    (initialCorner : others) = corners
    initNeighs = S.singleton $ head $ S.toList $ M.findWithDefault S.empty initialCorner borderAdj

    adj' = M.insert initialCorner initNeighs borderAdj

    clockWisePass = fmap fst $ snd $ evalRWS (bfs' (S.singleton $ head corners)) adj' (0, S.empty)

    pass1 = M.fromList $ fmap (second pure) $ snd $ evalRWS (bfs' (S.fromList e1)) adj (0, S.fromList e1)
    pass2 = M.fromList $ fmap (second pure) $ snd $ evalRWS (bfs' (S.fromList e2)) adj (0, S.fromList e2)

    coords = M.unionWith (++) pass1 pass2

    (e1, e2) = getEdges corners clockWisePass

    edge = findEdge borderAdj corners

    findEdge adj (startCorner : otherCorners) = bfs adj (not . S.null . S.intersection corners) (S.singleton startCorner) S.empty
      where
        corners = S.fromList otherCorners

main = TIO.getContents >>= print . (part1 &&& part2) . parse
