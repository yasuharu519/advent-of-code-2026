#!/usr/bin/env cabal
{- cabal:
build-depends: base, array, containers, bytestring
-}
import qualified Data.ByteString.Char8 as BS
import qualified Data.Array as A
import qualified Data.Set as S
import qualified Data.Map.Strict as M
import qualified Data.Sequence as Q
import Data.Ord (Down(Down))

type Pos = (Int, Int)
data Cell = Path | Crystal | Robot | Shelter deriving (Show, Eq)
type Board = A.Array Pos Cell

splitBoards :: [BS.ByteString] -> [[BS.ByteString]]
splitBoards rows = case dropWhile BS.null rows of
  []   -> []
  rest -> let (board, remaining) = break BS.null rest
          in board : splitBoards remaining

parseCell :: Char -> Cell
parseCell '.' = Path
parseCell '#' = Crystal
parseCell '@' = Robot
parseCell 'S' = Shelter

parseBoard :: [BS.ByteString] -> Board
parseBoard ls@(first:_) = A.listArray ((1, 1), (m, n)) [parseCell c | l <- ls, c <- BS.unpack l]
  where
    m = length ls
    n = BS.length first

part1 :: [Board] -> Int
part1 boards = product $ map getFactorOnBoard boards
  where
    getFactorOnBoard :: Board -> Int
    getFactorOnBoard board = sum $ map getMinPath robots
      where
        robots = [p | (p, Robot) <- A.assocs board]
        shelters = S.fromList [p | (p, Shelter) <- A.assocs board]

        getMinPath :: Pos -> Int
        getMinPath p = go S.empty [p]

        canMove :: Pos -> Bool
        canMove p = (A.inRange (A.bounds board) p) && (board A.! p /= Crystal)

        go :: S.Set Pos -> [Pos] -> Int
        go seen frontier
          | not (S.null (S.intersection shelters (S.fromList frontier))) = 0
          | otherwise = 1 + go seen' frontier'
          where
            seen' = S.union seen (S.fromList frontier)
            frontier' = S.toList (S.difference (S.fromList [p'
                | (i, j) <- frontier
                , p' <- [(i+1, j), (i-1, j), (i, j+1), (i, j-1)]
                , canMove p'
                ]) seen')

data Instruction = MoveLeft | MoveRight | MoveUp | MoveDown deriving (Show)

canMove :: Board -> Pos -> Bool
canMove arr p = (A.inRange (A.bounds arr) p) && (arr A.! p /= Crystal)

next :: Pos -> Instruction -> Pos
next (i, j) MoveLeft = (i, j-1)
next (i, j) MoveRight = (i, j+1)
next (i, j) MoveUp = (i-1, j)
next (i, j) MoveDown = (i+1, j)

move :: Board -> Pos -> Instruction -> Pos
move arr p d = let p' = next p d
               in if canMove arr p' then p' else p

type State = [Pos]

moveState :: Board -> State -> Instruction -> State
moveState board s d = [move board p d | p <- s]


part2 :: [Board] -> Int
part2 boards = product $ map getFactorOnBoard boards
  where
    getFactorOnBoard :: Board -> Int
    getFactorOnBoard board = go S.empty [robots]
      where
        robots = [p | (p, Robot) <- A.assocs board]
        shelters = S.fromList [p | (p, Shelter) <- A.assocs board]

        isGoal = all (`S.member` shelters)

        go :: S.Set State -> [State] -> Int
        go seen frontier
          | any isGoal frontier = 0
          | null frontier = error "No reachable goal"
          | otherwise = 1 + go seen' frontier'
          where
            seen' = S.union seen (S.fromList frontier)
            frontier' = S.toList (S.difference (S.fromList
                [ moveState board s d
                | s <- frontier
                , d <- [MoveLeft, MoveRight, MoveDown, MoveUp]
                ]) seen')

part2' :: [Board] -> Int
part2' = product . map getFactorOnBoard
  where
    getFactorOnBoard :: Board -> Int
    getFactorOnBoard board =
      case estimate robots of
        Nothing -> error "A robot cannot reach any shelter"
        Just h  -> search (S.singleton (h, Down 0, robots))
                          (M.singleton robots 0)
      where
        robots = [p | (p, Robot) <- A.assocs board]
        shelters = S.fromList [p | (p, Shelter) <- A.assocs board]
        isGoal = all (`S.member` shelters)
        dirs = [MoveLeft, MoveRight, MoveDown, MoveUp]

        -- 全シェルターを距離0として、盤面を一度だけBFS。
        distances :: M.Map Pos Int
        distances =
          bfs (Q.fromList starts) (M.fromList [(p, 0) | p <- starts])
          where starts = S.toList shelters

        bfs queue dist =
          case Q.viewl queue of
            Q.EmptyL -> dist
            p Q.:< rest ->
              let d = dist M.! p
                  fresh = [q | dir <- dirs, let q = next p dir
                             , canMove board q, M.notMember q dist]
                  dist' = foldl' (\m q -> M.insert q (d + 1) m) dist fresh
                  queue' = foldl' (Q.|>) rest fresh
              in bfs queue' dist'

        estimate :: State -> Maybe Int
        estimate state = maximum . (0 :) <$> traverse (`M.lookup` distances) state

        search queue best =
          case S.minView queue of
            Nothing -> error "No reachable goal"
            Just ((_, Down g, state), rest)
              | M.lookup state best /= Just g -> search rest best
              | isGoal state -> g
              | otherwise ->
                  let states = map (moveState board state) dirs
                      (queue', best') = foldl' (enqueue (g + 1)) (rest, best) states
                  in search queue' best'

        enqueue g (queue, best) state
          | maybe False (<= g) (M.lookup state best) = (queue, best)
          | otherwise =
              case estimate state of
                Nothing -> (queue, best)
                Just h  -> (S.insert (g + h, Down g, state) queue,
                            M.insert state g best)

main :: IO ()
main = do
  boards <- map parseBoard . splitBoards . BS.lines <$> BS.getContents

  print $ part1 boards
  print $ part2' boards
