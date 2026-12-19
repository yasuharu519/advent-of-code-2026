#!/usr/bin/env cabal
{- cabal:
build-depends: base, array, containers, bytestring
-}
import qualified Data.ByteString.Char8 as BS
import Data.List (sort)

data Op = Add Int | SubFrom Int
data Cond = SmallerThan Int | LargerThan Int
data Instr = Instr Op (Maybe Cond)

parse :: String -> Maybe Instr
parse l = case words l of
  "acc" : "=" : "acc" : "+" : d :rest -> Just (Instr (Add (read d)) (parseCond rest))
  "acc" : "=" : d : "-" : "acc" :rest -> Just (Instr (SubFrom (read d)) (parseCond rest))
  _ -> Nothing
  where
    parseCond :: [String] -> Maybe Cond
    parseCond ["if", "acc", "<", d] = Just (SmallerThan (read d))
    parseCond ["if", "acc", ">", d] = Just (LargerThan (read d))
    parseCond _ = Nothing

part1 :: [Instr] -> Int -> Int
part1 ops initial = foldl' step initial ops
  where
    step :: Int -> Instr -> Int
    step acc (Instr (Add d) cond) = if match cond acc then acc + d else acc
    step acc (Instr (SubFrom d) cond) = if match cond acc then d - acc else acc

    match :: Maybe Cond -> Int -> Bool
    match (Just (SmallerThan th)) acc = acc < th
    match (Just (LargerThan th)) acc = acc > th
    match Nothing _ = True

part2 :: [Instr] -> Int -> Int
part2 ops target = count $ foldl' (\ranges op -> merge (step ranges op))
                 [(target, target)] (reverse ops)
  where
    step :: [(Int, Int)] -> Instr -> [(Int, Int)]
    step ranges (Instr (Add d) Nothing) =
      [(l - d, r - d) | (l, r) <- ranges]

    step ranges (Instr (SubFrom d) Nothing) =
      [(d - r, d - l) | (l, r) <- ranges]

    step ranges (Instr (Add d) (Just (SmallerThan th))) =
      executed ++ skipped
      where
        executed =
          [(lo, hi) | (l, r) <- ranges
                    , let lo = l - d
                    , let hi = min (r - d) (th - 1)
                    , lo <= hi]
        skipped =
          [(lo, r) | (l, r) <- ranges
                   , let lo = max l th
                   , lo <= r]

    step ranges (Instr (Add d) (Just (LargerThan th))) =
      executed ++ skipped
      where
        executed =
          [(lo, hi) | (l, r) <- ranges
                    , let lo = max (l - d) (th + 1)
                    , let hi = r - d
                    , lo <= hi]
        skipped =
          [(l, hi) | (l, r) <- ranges
                   , let hi = min r th
                   , l <= hi]

    step ranges (Instr (SubFrom d) (Just (SmallerThan th))) =
      executed ++ skipped
      where
        executed =
          [(lo, hi) | (l, r) <- ranges
                    , let lo = d - r
                    , let hi = min (d - l) (th - 1)
                    , lo <= hi]
        skipped =
          [(lo, r) | (l, r) <- ranges
                   , let lo = max l th
                   , lo <= r]

    step ranges (Instr (SubFrom d) (Just (LargerThan th))) =
      executed ++ skipped
      where
        executed =
          [(lo, hi) | (l, r) <- ranges
                    , let lo = max (d - r) (th + 1)
                    , let hi = d - l
                    , lo <= hi]
        skipped =
          [(l, hi) | (l, r) <- ranges
                   , let hi = min r th
                   , l <= hi]

    count = sum . map (\(l, r) -> r - l + 1)
    merge = reverse . foldl' join [] . sort

    join ((l0, r0) : rest) (l, r)
      | l <= r0 + 1 = (l0, max r0 r) : rest
    join acc range = range : acc

main :: IO ()
main = do
  ls <- map BS.unpack . BS.lines <$> BS.getContents

  let ops = case (traverse parse ls) of
              Just ps -> ps
              Nothing -> error "Illegal lines found"

  print $ part1 ops 2026
  print $ part2 ops 2026
