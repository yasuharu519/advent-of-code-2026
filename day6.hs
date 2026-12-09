#!/usr/bin/env cabal
{- cabal:
build-depends: base, vector, containers, bytestring, array
-}

import qualified Data.ByteString.Char8 as BS
import qualified Data.IntSet as IS
import qualified Data.IntMap as IM
import qualified Data.Array as A

import Data.List (transpose, intercalate, find)
import Data.Char (digitToInt, intToDigit)
import qualified Data.IntSet as IS
import Data.Maybe (fromJust)
import qualified Data.IntMap as IM
import Debug.Trace (traceShowId)

splitArrow :: BS.ByteString -> Maybe (BS.ByteString, BS.ByteString)
splitArrow s =
  let (lhs, rhs) = BS.breakSubstring (BS.pack "-") s
  in if BS.null rhs
       then Nothing
       else Just (lhs, BS.drop 1 rhs)

parseConnection :: BS.ByteString -> (Int, [Int])
parseConnection l = let (lhs, rhs) = fromJust (splitArrow l)
                    in (read (BS.unpack lhs), map (read . BS.unpack) (BS.split ',' rhs))

type Graph = IM.IntMap IS.IntSet
type Point = (Int, Int)

sub :: Point -> Point -> Point
sub (x, y) (s, t) = (x - s, y - t)

add :: Point -> Point -> Point
add (x, y) (s, t) = (x + s, y + t)

formatPoint :: Point -> String
formatPoint (x, y) = show x ++ "," ++ show y


part1 :: [BS.ByteString] -> Int
part1 ls = go neighbors
  where
    connections = map parseConnection ls
    neighbors = IM.fromListWith (IS.union) [c | (a, bs) <- connections, b <- bs, c <- [(a, IS.singleton b), (b, IS.singleton a)]]

    go :: IM.IntMap IS.IntSet -> Int
    go ng = case IM.keys ng of
              [k] -> k
              _ -> let outline = IS.fromList $ map fst $ filter ((< 4) . IS.size .  snd) (IM.assocs ng)
                       inside = IM.withoutKeys ng outline
                       ng' = IM.map (\neighbors -> IS.difference neighbors outline) inside
                   in go ng'

part2 :: [BS.ByteString] -> Point
part2 ls = case transform of
             Just t -> t ((idToPos IM.! 2026) `sub` (idToPos IM.! 1)) `add` pos1
             Nothing -> error "Couldn't find transform function"
  where
    connections = map parseConnection ls

    neighbors :: Graph
    neighbors = IM.fromListWith (IS.union) [c | (a, bs) <- connections, b <- bs, c <- [(a, IS.singleton b), (b, IS.singleton a)]]

    -- 基本のケース
    baseCase = build neighbors (walkTop neighbors corner right)
      where
        corners = IM.keys $ IM.filter ((== 2) . IS.size) neighbors
        corner = case corners of
                   k:_ -> k
                   [] -> error "Couldn't find edge"
        right = head $ IS.toList (neighbors IM.! corner)

    -- Position ごとの ID
    posIds = A.listArray ((0, 0), (n-1, n-1)) (concat baseCase)
      where
        n = length baseCase

    -- ID ごとの Position
    idToPos = IM.fromList [(e, i) | (i, e) <- A.assocs posIds]

    pos1, pos2, pos3 :: Point
    pos1 = (47, 30)
    pos2 = (29, 59)
    pos3 = (56, 35)

    v12 = pos2 `sub` pos1
    v13 = pos3 `sub` pos1

    rot90 :: Point -> Point
    rot90 (x, y) = (-y, x)

    flipY :: Point -> Point
    flipY (x, y) = (x, -y)

    transforms :: [Point -> Point]
    transforms = rotations ++ map (. flipY) rotations
      where
        rotations = take 4 $ iterate (rot90 .) id

    transform :: Maybe (Point -> Point)
    transform = find g transforms
      where
        g :: (Point -> Point) -> Bool
        g f = (f v12) == v12' && (f v13) == v13'

        v12' = (idToPos IM.! 2) `sub` (idToPos IM.! 1)
        v13' = (idToPos IM.! 3) `sub` (idToPos IM.! 1)


    walkTop :: Graph -> Int -> Int -> [Int]  -- 左上とその右隣から、上の辺を作る
    walkTop g corner right = corner : go corner right
      where
        degree x = IS.size (g IM.! x)

        go prev curr
          | degree curr == 2 = [curr]
          | otherwise =
              case [x | x <- IS.toList (g IM.! curr), x /= prev, degree x < 4] of
                [next] -> curr : go curr next
                _      -> error "Invalid edge case"


    nextRow :: Graph -> [Int] -> [Int] -> Maybe [Int]
    nextRow g prev curr = traverse below curr
      where
        placed = IS.fromList (prev ++ curr)

        below :: Int -> Maybe Int
        below x =
          case IS.toList (IS.difference (g IM.! x) placed) of
            [y] -> Just y
            _ -> Nothing

    build :: Graph -> [Int] -> [[Int]]
    build g = go []
      where
        go prev curr =
          curr : case nextRow g prev curr of
            Nothing -> []
            Just next -> go curr next


main :: IO ()
main = do
  ls <- BS.lines <$> BS.getContents

  print $ part1 ls
  putStrLn $ formatPoint $ part2 ls
