#!/usr/bin/env cabal
{- cabal:
build-depends: base, vector, containers, bytestring, array, sbv
-}

import qualified Data.ByteString.Char8 as BS
import qualified Data.IntSet as IS
import qualified Data.Set as S
import qualified Data.IntMap as IM
import qualified Data.Map.Strict as M
import qualified Data.Array as A
import Data.SBV (AlgReal, sReal, constrain, runSMTWith, z3, (.==))
import Data.SBV.Control (CheckSatResult(Sat), checkSat, getValue, query)
import Data.List (transpose, intercalate, find)
import Data.Char (digitToInt, intToDigit)
import Text.Read (readMaybe)
import Data.Maybe (fromJust)
import Control.Monad (forM_, forM)

lowerBound :: (Int -> Bool) -> Int -> Int -> Int
lowerBound p = go
  where
    go lo hi
      | lo >= hi = lo
      | p mid = go lo mid
      | otherwise = go (mid + 1) hi
      where
        mid = (lo + hi) `div` 2

part1 :: String -> Int -> Int -> String
part1 seed start l = take l . drop (start - 1) . snd $  until ((>= start + l) . length . snd) grow (1, seed)
  where
    grow :: (Int, String) -> (Int, String)
    grow (n, s) = (n + 1, s ++ reverse chunk)
      where
        chunk = take n (drop (n-1) s)

part2 :: String -> Int -> Int -> String
part2 seed start l = [getSelected i | i <- [start .. start + l - 1]]
  where
    -- 指定された index の文字が何かを調べて返す
    getSelected :: Int -> Char
    getSelected idx
      | idx <= length seed = seed !! (idx - 1)
      | otherwise = getSelected source
      where
        seedLen = length seed
        longEnough n = seedLen + n * (n + 1) `div` 2 >= idx
        hi = until longEnough (* 2) 1
        n  = lowerBound longEnough 1 hi

        prevLen = seedLen + (n-1) * n `div` 2
        offset = idx - prevLen
        source  = 2 * n - offset

main :: IO ()
main = do
  seed <- (!! 1) . words <$> getLine :: IO String
  passStart <- read . (!! 2) . words <$> getLine :: IO Int
  passLength <- read . (!! 2) . words <$> getLine :: IO Int

  let offset = 100000000000000

  putStrLn $ part1 seed passStart passLength
  putStrLn $ part2 seed (offset + passStart) passLength
