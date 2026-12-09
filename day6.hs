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

parseConnection :: BS.ByteString -> (Int, [Int])
parseConnection l = case BS.split '-' l of
                      (x:xs) -> (read (BS.unpack x), map (read . BS.unpack) xs)
                      _ -> error "Parse error"


type Graph = IM.IntMap IS.IntSet
type Point = (Int, Int)

buildGraph :: [BS.ByteString] -> Graph
buildGraph ls = IM.fromListWith IS.union
  [ edge
  | line <- ls
  , let (lhs, rhs) = BS.break (== '-') line
        a = readId lhs
  , b <- map readId (BS.split ',' (BS.drop 1 rhs))
  , edge <- [(a, IS.singleton b), (b, IS.singleton a)]
  ]
  where
    readId = read . BS.unpack

buildGrid :: Graph -> [[Int]]
buildGrid graph = rows [] (walkTop corner right)
  where
    adjacent x = graph IM.! x
    degree = IS.size . adjacent
    corner = head [x | x <- IM.keys graph, degree x == 2]
    right = IS.findMin (adjacent corner)

    walkTop :: Int -> Int -> [Int]  -- 左上とその右隣から、上の辺を作る
    walkTop prev curr
      | degree curr == 2 = [prev, curr]
      | otherwise =
          case [x | x <- IS.toList (adjacent curr), x /= prev, degree x < 4] of
            [next] -> prev : walkTop curr next
            _      -> error "Invalid edge case"

    rows prev curr =
      curr : maybe [] (rows curr) (nextRow prev curr)

    nextRow :: [Int] -> [Int] -> Maybe [Int]
    nextRow prev curr = traverse below curr
      where
        placed = IS.fromList (prev ++ curr)

        below :: Int -> Maybe Int
        below x = case IS.toList (IS.difference (adjacent x) placed) of
          [y] -> Just y
          _ -> Nothing


add, sub :: Point -> Point -> Point
add (x, y) (s, t) = (x + s, y + t)
sub (x, y) (s, t) = (x - s, y - t)

formatPoint :: Point -> String
formatPoint (x, y) = show x ++ "," ++ show y


transforms :: [Point -> Point]
transforms = rotations ++ map (. flipY) rotations
  where
    rotations = take 4 $ iterate (rot90 .) id
    rot90 (x, y) = (-y, x)
    flipY (x, y) = (x, -y)

fitTransform :: [(Point, Point)] -> Maybe (Point -> Point)
fitTransform [] = Nothing
fitTransform ((baseOrigin, targetOrigin):anchors) =
  find matches (map place transforms)
  where
    place :: (Point -> Point) -> Point -> Point
    place orient p = add targetOrigin (orient (sub p baseOrigin))
    matches f = all (\(base, target) -> f base == target) anchors


part1 :: [BS.ByteString] -> Int
part1 ls = go (buildGraph ls)
  where
    go :: IM.IntMap IS.IntSet -> Int
    go ng = case IM.keys ng of
              [k] -> k
              _ -> let outline = IS.fromList $ map fst $ filter ((< 4) . IS.size .  snd) (IM.assocs ng)
                       inside = IM.withoutKeys ng outline
                       ng' = IM.map (\neighbors -> IS.difference neighbors outline) inside
                   in go ng'

part2 :: [BS.ByteString] -> Point
part2 ls = case fitTransform anchors of
  Just t -> t (base 2026)
  Nothing -> error "Couldn't find transform function"
  where
    graph = buildGraph ls
    -- ID ごとの Position
    idToPos = IM.fromList [(e, (i, j)) | (i, l) <- zip [0..] (buildGrid graph), (j, e) <- zip [0..] l]
    base = (idToPos IM.!)
    anchors = [(base 1, (47, 30)), (base 2, (29, 59)), (base 3, (56, 35))]


main :: IO ()
main = do
  ls <- BS.lines <$> BS.getContents

  print $ part1 ls
  putStrLn $ formatPoint $ part2 ls
