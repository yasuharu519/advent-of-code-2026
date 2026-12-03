#!/usr/bin/env cabal
{- cabal:
build-depends: base, vector, containers
-}

import qualified Data.IntMap as IM
import Data.List (sortOn)
import Data.Ord (Down(..))
import Debug.Trace
import qualified Data.IntMap as IM
import Data.Maybe (listToMaybe)


waypoints :: String
waypoints = cycle "roygbv"

charToIndex :: Char -> Int
charToIndex 'r' = 0
charToIndex 'o' = 1
charToIndex 'y' = 2
charToIndex 'g' = 3
charToIndex 'b' = 4
charToIndex 'v' = 5

-- waypoints が与えられ、それに program が与えられる
-- program を実行するのに移動する合計コストを求める
part1 :: String -> Int
part1 = go 0 (tail waypoints)
  where
    go :: Int -> String -> String -> Int
    go cost waypoints [] = cost
    go cost (x:xs) pg@(y:ys)
      | x == y = go (cost + 1) xs ys
      | otherwise = go (cost + 1) xs pg

-- 常に一番遠い距離を取るとして、program を書き換えるとする
part2 :: String -> Int
part2 pg = go (charToIndex 'r') counter 0
  where
    counter = IM.fromListWith (+) [(charToIndex c, 1) | c <- pg]
    next cur counts = listToMaybe
      [ (j, d)
      | d <- [6, 5 .. 1]
      , let j = (cur + d) `mod` 6
      , IM.findWithDefault 0 j counts > 0
      ]

    go cur counts total =
      case next cur counts of
        Nothing     -> total
        Just (j, d) -> go j (IM.adjust (subtract 1) j counts) (total + d)


main :: IO ()
main = do
  l <- getLine

  putStrLn "========== part1 =========="
  print $ part1 "obbvb"
  print $ part1 "roygbv"
  print $ part1 "vbgyor"
  print $ part1 "vvvvvv"
  print $ part1 l

  putStrLn "========== part2 =========="
  print $ part2 "roygbvroygbvroygbv"
  print $ part2 l
