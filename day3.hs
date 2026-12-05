#!/usr/bin/env cabal
{- cabal:
build-depends: base, vector, containers, bytestring
-}

import qualified Data.IntMap as IM
import Data.List (sortOn, tails, sort)
import Data.Ord (Down(..))
import Debug.Trace
import qualified Data.IntMap as IM
import Data.Maybe (listToMaybe)
import qualified Data.ByteString.Char8 as BS
import qualified Data.Set as S
import qualified Data.IntMap as IM

part1 :: [BS.ByteString] -> Int
part1 lines = go 0 (IM.keys cols)
  where
    trees = [(i, j)
            | (i, line) <- zip [0..] lines
            , (j, c) <- zip [0..] (BS.unpack line)
            , c == '#']
    treeSet = S.fromList trees
    cols = IM.map sort $ IM.fromListWith (++) [(j, [i]) | (i, j) <- trees]

    go :: Int -> [Int] -> Int
    go acc [] = acc
    go acc (x:xs) = go (acc + count x) xs

    -- ある列をベースにカウントする
    count :: Int -> Int
    count j
      | length rs <= 1 = 0
      | otherwise = length [True | (a, b) <- pairs, checkSquare a b]
      where
        rs = IM.findWithDefault [] j cols
        pairs = [(y, z) | (y:ys) <- tails rs, z <- ys]
        checkSquare a b = S.member (a, j+d) treeSet && S.member (b, j + d) treeSet
          where
            d = b - a

part2 :: [BS.ByteString] -> Int
part2 lines = (sum [1 | (t1, t2) <- pairs, check t1 t2]) `div` 2
  where
    trees = [(i, j)
            | (i, line) <- zip [0..] lines
            , (j, c) <- zip [0..] (BS.unpack line)
            , c == '#']
    treeSet = S.fromList trees
    pairs = [(s, t) | s:rest <- tails trees, t <- rest]
    check (s1, t1) (s2, t2) = S.member p1 treeSet && S.member p2 treeSet
      where
        v = (s2 - s1, t2 - t1)
        v' = (t2 - t1, s1 - s2)
        p1 = (s1 + fst v', t1 + snd v')
        p2 = (s2 + fst v', t2 + snd v')

main :: IO ()
main = do
  lines <- BS.lines <$> BS.getContents

  print $ part1 lines
  print $ part2 lines
