#!/usr/bin/env cabal
{- cabal:
build-depends: base, vector, containers, bytestring
-}

import Data.List (transpose, intercalate)
import qualified Data.ByteString.Char8 as BS
import Data.Char (digitToInt, intToDigit)
import qualified Data.IntSet as IS

data Operation
    = TypeA Int
    | MultiplyA Int
    | DivideA Int
    | TransitA Int Int
    | Oct
    | Backspace
    deriving Show

parseOps :: String -> [Operation]
parseOps = map parseOp . words

parseOp :: String -> Operation
parseOp "[bksp]" = Backspace
parseOp "[oct]" = Oct
parseOp ('[':a:']':[]) = TypeA (digitToInt a)
parseOp ('[':'*':a:']':[]) = MultiplyA (digitToInt a)
parseOp ('[':'/':a:']':[]) = DivideA (digitToInt a)
parseOp ('[':a:'-':'>':b:']':[]) = TransitA (digitToInt a) (digitToInt b)

convertOct :: Int -> Int
convertOct 0 = 0
convertOct n = let (d, m) = n `divMod` 8 in (10 * convertOct d) + m

applyOp :: Operation -> Int -> Int
applyOp (TypeA a) current = current * 10 + a
applyOp (MultiplyA a) current = current * a
applyOp (DivideA a) current = current `div` a
applyOp (TransitA a b) current = read ([if c == (intToDigit a) then (intToDigit b) else c | c <- (show current)])
applyOp Oct current = convertOct current
applyOp Backspace current = current `div` 10

applyOps :: [Operation] -> Int -> [Int]
applyOps ops m = map (\o -> applyOp o m) ops

part1 :: [Operation] -> Int
part1 ops = sum (IS.toList (IS.unions layers))
  where
    layers = take 4 (iterate step (IS.singleton 0))

    step :: IS.IntSet -> IS.IntSet
    step current =  IS.fromList
      [j | i <- IS.toList current, j <- applyOps ops i]

part2 ops = go IS.empty (IS.singleton 0)
  where
    go seen frontier
      | IS.null frontier = sum (IS.toList seen)
      | otherwise = go seen' frontier'
      where
        seen' = IS.union seen frontier
        next = IS.fromList
          [ j
          | i <- IS.toList frontier
          , j <- applyOps ops i
          , j < 10000
          ]
        frontier' = IS.difference next seen'

main :: IO ()
main = do
  ops <- parseOps . BS.unpack <$> BS.getLine

  print $ part1 ops
  print $ part2 ops
