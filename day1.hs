#!/usr/bin/env cabal
{- cabal:
build-depends: base, vector, containers
-}

import qualified Data.IntMap as IM
import Data.List (sortOn)
import Data.Ord (Down(..))

countId ids = IM.fromListWith (+) [(i, 1)| i <- ids]

-- f で sort したものを n 個取る
takeNBy n f l = take n (sortOn f l)

-- 一番出ている ID を三つ選ぶ
-- その後、それらを掛け合わせたものが答え
part1 :: [Int] -> Int
part1 ids = product (map fst (takeNBy 3 (Down . snd) (IM.assocs (countId ids))))

-- 一番少ない ID を3つ選んで掛け合わせる
part2 :: [Int] -> Int
part2 ids = product (map fst (takeNBy 3 (snd) (IM.assocs (countId ids))))

main :: IO ()
main = do
  c <- map read . lines <$> getContents :: IO [Int]

  print $ part1 c
  print $ part2 c
