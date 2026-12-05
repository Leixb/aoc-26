module Main where

import Data.Char (isDigit)
import Data.Functor
import Data.Set qualified as S
import Data.Text qualified as T
import GHC.Internal.Numeric (showOct)
import Text.ParserCombinators.ReadP

parser :: ReadP [Int -> Int]
parser =
    (`sepBy` char ' ') $
        between (char '[') (char ']') $
            choice
                [ appendP
                , multP
                , divP
                , replaceP
                , octP
                , bkspP
                ]
  where
    num = read <$> munch1 isDigit

    appendP = do
        n <- munch1 isDigit
        return (\x -> read $ show x ++ n)

    multP = do
        n <- char '*' *> num
        return (* n)

    divP = do
        n <- char '/' *> num
        return (`div` n)

    replaceP = do
        a <- T.pack . pure <$> satisfy isDigit
        string "->"
        b <- T.pack . pure <$> satisfy isDigit
        return $ (read . T.unpack . T.replace a b) . T.pack . show

    octP = string "oct" $> (read . (`showOct` ""))
    bkspP = string "bksp" $> (`div` 10)

parse = fst . last . readP_to_S parser

part1 fl = S.foldl' (+) 0 $ step1 $ step1 $ step1 (S.singleton 0)
  where
    step1 n = S.fromList $ S.toList n >>= (\x -> ($ x) <$> fl)

main = getContents >>= print . part1 . parse
