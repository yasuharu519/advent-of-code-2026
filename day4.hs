#!/usr/bin/env cabal
{- cabal:
build-depends: base, vector, containers, bytestring
-}

import Data.List (transpose, intercalate)
import qualified Data.ByteString.Char8 as BS

chunks :: Int -> [a] -> [[a]]
chunks k xs
  | k <= 0 || null xs = []
  | otherwise = let (block, rest) = splitAt k xs
                in block : chunks k rest

getMinInstruction :: String -> Int
getMinInstruction s = go 1
  where
    n = length s

    validColumn :: String -> Bool
    validColumn col =
      case filter (/= '?') col of
        [] -> True
        (c : cs) -> all (== c) cs

    go :: Int -> Int
    go l
      | l == n = n
      | all (validColumn) (transpose (chunks l s)) = l
      | otherwise = go (l + 1)


part1 :: [BS.ByteString] -> Int
part1 lines = sum (map (getMinInstruction . BS.unpack) lines)

part2 :: [BS.ByteString] -> Int
part2 lines = getMinInstruction . BS.unpack $ BS.intercalate BS.empty lines

main :: IO ()
main = do
  lines <- BS.lines <$> BS.getContents

  print $ part1 lines
  print $ part2 lines
