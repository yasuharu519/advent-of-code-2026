#!/usr/bin/env cabal
{- cabal:
build-depends: base, array, containers
-}
import Control.Monad (forM, forM_)
import Control.Monad.ST (ST, runST)
import Data.Array.ST (STArray, getAssocs, getBounds, newListArray, readArray, writeArray)
import Data.Ix (inRange)
import Data.List (minimumBy)
import Data.Ord (comparing)
import qualified Data.Set as S

type Pos = (Int, Int)
type Grid s = STArray s Pos Cell
data Dir = N | E | S | W deriving Eq
data Pipe = NS | EW | NE | NW | SE | SW deriving (Enum, Bounded)
data Cell = Unknown | Blocked | Fixed Pipe

opposite :: Dir -> Dir
opposite N = S
opposite E = W
opposite S = N
opposite W = E

ports :: Pipe -> [Dir]
ports NS = [N,S]
ports EW = [E,W]
ports NE = [N,E]
ports NW = [N,W]
ports SE = [S,E]
ports SW = [S,W]

neighbors :: Pos -> [(Dir, Pos)]
neighbors (r,c) =
  [(N,(r-1,c)), (E,(r,c+1)), (S,(r+1,c)), (W,(r,c-1))]

around :: Pos -> [Pos]
around = map snd . neighbors

parseCell :: Char -> Cell
parseCell '.' = Unknown
parseCell '#' = Blocked
parseCell '|' = Fixed NS
parseCell '-' = Fixed EW
parseCell 'L' = Fixed NE
parseCell 'J' = Fixed NW
parseCell 'F' = Fixed SE
parseCell '7' = Fixed SW
parseCell c   = error ("Invalid tile: " ++ [c])

cost :: Pipe -> Int
cost NS = 2
cost EW = 3
cost SE = 5
cost SW = 7
cost NE = 11
cost NW = 13

printTime :: Grid s -> ST s Int
printTime grid = do
  cells <- getAssocs grid
  pure $ sum [cost p * (r + 1000 * (c-1)) | ((r,c), Fixed p) <- cells]

readCell :: Grid s -> Pos -> ST s Cell
readCell grid pos = do
  b <- getBounds grid
  if inRange b pos then readArray grid pos else pure Blocked

candidatesAt :: Grid s -> Pos -> ST s [Pipe]
candidatesAt grid pos = do
  ns <- forM (neighbors pos) $ \(d,q) -> do
    cell <- readCell grid q
    pure (d,cell)
  let fits p (d,cell) = case cell of
        Unknown -> True
        Blocked -> not (elem d (ports p))
        Fixed q -> elem d (ports p) == elem (opposite d) (ports q)
  pure [p | p <- [minBound .. maxBound], all (fits p) ns]

-- 失敗した場合にも、この呼び出しで確定したマスを返す。
propagate :: Grid s -> [Pos] -> ST s (Bool, [Pos])
propagate grid = go []
  where
    go changed [] = pure (True, changed)
    go changed (pos:pending) = do
      cell <- readCell grid pos
      case cell of
        Unknown -> do
          ps <- candidatesAt grid pos
          case ps of
            []  -> pure (False, changed)
            [p] -> do
              writeArray grid pos (Fixed p)
              go (pos:changed) (around pos ++ pending)
            _   -> go changed pending
        _ -> go changed pending

-- 始点からたどれる配線が閉ループなら、そのマス数を返す。
closedSize :: Grid s -> Pos -> ST s (Maybe Int)
closedSize grid start = walk S.empty [start]
  where
    walk seen [] = pure (Just (S.size seen))
    walk seen (pos:pending)
      | S.member pos seen = walk seen pending
      | otherwise = do
          cell <- readCell grid pos
          case cell of
            Fixed p -> do
              let exits = [(d,q) | (d,q) <- neighbors pos, elem d (ports p)]
              linked <- forM exits $ \(d,q) -> do
                other <- readCell grid q
                pure $ case other of
                  Fixed p' -> elem (opposite d) (ports p')
                  _        -> False
              if and linked
                then walk (S.insert pos seen) (map snd exits ++ pending)
                else pure Nothing
            _ -> pure Nothing

anyM :: Monad m => (a -> m Bool) -> [a] -> m Bool
anyM _ [] = pure False
anyM f (x:xs) = do
  yes <- f x
  if yes then pure True else anyM f xs

search :: Grid s -> Pos -> Int -> S.Set Pos -> ST s Bool
search grid start total = go
  where
    go remaining
      | S.null remaining = (== Just total) <$> closedSize grid start
      | otherwise = do
          choices <- forM (S.toList remaining) $ \pos ->
            (,) pos <$> candidatesAt grid pos
          let (pos, ps) = minimumBy (comparing (length . snd)) choices
          try remaining pos ps

    try _ _ [] = pure False
    try remaining pos (p:ps) = do
      writeArray grid pos (Fixed p)
      (consistent, forced) <- propagate grid (around pos)
      let trail = pos : forced
      solved <- if not consistent
        then pure False
        else do
          smallLoop <- anyM (\q -> maybe False (< total) <$> closedSize grid q) trail
          if smallLoop then pure False else go (foldr S.delete remaining trail)
      if solved
        then pure True
        else do
          forM_ trail $ \q -> writeArray grid q Unknown
          try remaining pos ps

solve :: [String] -> (Int, Maybe Int)
solve rows@(first:_)
  | not (null first) && all ((== length first) . length) rows = runST $ do
      let b = ((1,1), (length rows, length first))
      grid <- newListArray b (map parseCell (concat rows))
      original <- getAssocs grid
      (consistent, _) <- propagate grid [pos | (pos, Unknown) <- original]
      if not consistent then error "Inconsistent board" else do
        p1 <- printTime grid
        cells <- getAssocs grid
        let rest = S.fromList [pos | (pos, Unknown) <- cells]
            traces = [pos | (pos, cell) <- cells, isTrace cell]
        case traces of
          [] -> pure (p1, Nothing)
          start:_ -> do
            solved <- search grid start (length traces) rest
            p2 <- if solved then Just <$> printTime grid else pure Nothing
            pure (p1, p2)
  where
    isTrace Blocked = False
    isTrace _       = True
solve _ = error "Expected a nonempty rectangular board"

main :: IO ()
main = do
  rows <- lines <$> getContents
  let (p1, p2) = solve rows
  print p1
  print (maybe (error "No single loop") id p2)
