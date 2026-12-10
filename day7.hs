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

type Name = String
type Point = (Int, Int)

data Rule
  = At Point
  | From Point Name
  | Between Name Name
  deriving Show

parsePoint :: String -> Maybe Point
parsePoint s = case break (== ',') s of
  (x, ',':y) -> (,) <$> signed x <*> signed y
  _ -> Nothing
  where
    signed ('+':ds) = readMaybe ds
    signed ds = readMaybe ds

parse :: String -> Maybe (Name, Rule)
parse line = case words line of
  [name, "is", "at", xy] -> (\p -> (name, At p)) <$> parsePoint xy
  [name, "is", xy, "from", target] -> (\p -> (name, From p target)) <$> parsePoint xy
  [name, "is", "between", a, "and", b] -> Just (name, Between a b)
  _ -> Nothing


-- 各ポイントの位置情報
positions :: [(Name, Rule)] -> M.Map Name Point
positions rules = go known [r | r@(name, rule) <- rules, M.notMember name known]
  where
    -- 最初から確定している地点
    known :: M.Map Name Point
    known = M.fromList [(name, p) | (name, At p) <- rules]

    -- known で確定するもの
    getDetermined :: M.Map Name Point -> [(Name, Rule)] -> [(Name, Rule)]
    getDetermined current rs = [r | r <- rs, canBeDetermined r]
      where
        canBeDetermined (name, (At _)) = True
        canBeDetermined (name, (From _ d)) = M.member d current
        canBeDetermined (name, (Between a b)) = M.member a current && M.member b current

    -- 探索の実施
    go :: M.Map Name Point -> [(Name, Rule)] -> M.Map Name Point
    go current [] = current
    go current rest = if M.null determined then current else go next rest'
      where
        determined = M.fromList (map getPosition (getDetermined current rest))

        next = M.union current determined
        rest' = filter ((\k -> M.notMember k next) . fst) rest

        getPosition (name, At p) = (name, p)
        getPosition (name, From p target) = (name, (x+s, y+t))
          where
            (x, y) = current M.! target
            (s, t) = p
        getPosition (name, Between a b) = (name, ((x + s) `div`2, (y + t) `div` 2))
          where
            (x, y) = current M.! a
            (s, t) = current M.! b

part1 :: [(Name, Rule)] -> Point
part1 rules = M.findWithDefault (-1, -1) "SHOVEL" (positions rules)


part2 :: [(Name, Rule)] -> IO (AlgReal, AlgReal)
part2 rules = runSMTWith z3 $ do
  let names = S.toList $ S.fromList [n | (name, rule) <- rules, n <- name : refs rule]

  vars <- fmap M.fromList $ forM names $ \n -> do
    x <- sReal ("x_" ++ n)
    y <- sReal ("y_" ++ n)
    pure (n, (x, y))

  let coord n = vars M.! n
      constrainAxis getVar getNum = forM_ rules $ \(n, rule) -> do
        let v = getVar . coord
            k = fromIntegral . getNum
        case rule of
          At p        -> constrain (v n .== k p)
          From d a    -> constrain (v n - v a .== k d)
          Between a b -> constrain (2 * v n .== v a + v b)

  constrainAxis fst fst
  constrainAxis snd snd

  query $ do
    result <- checkSat
    case result of
      Sat -> let (x, y) = coord "X"
             in (,) <$> getValue x <*> getValue y
      _   -> error ("Z3: " ++ show result)
  where
    refs (At _)        = []
    refs (From _ a)    = [a]
    refs (Between a b) = [a, b]

main :: IO ()
main = do
  rules <- fromJust . traverse parse . map BS.unpack . BS.lines <$> BS.getContents

  print $ part1 rules
  part2 rules >>= print
