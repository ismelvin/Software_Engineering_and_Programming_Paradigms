module Logic where  -- do NOT CHANGE export of module

-- IMPORTS HERE
-- Note: Imports allowed that DO NOT REQUIRE TO CHANGE package.yaml, e.g.:
--       import Data.Char

import Board
import Data.Char(digitToInt, ord, chr)
import Data.Maybe()

data Move = Move {start :: Pos, target :: Pos}

instance Show Move where
  show (Move (Pos startC startR) (Pos targetC targetR)) = [startC] ++ show startR ++ "-" ++ [targetC] ++ show targetR

instance Eq Move where
  (==) (Move (Pos sc1 sr1) (Pos tc1 tr1)) (Move (Pos sc2 sr2) (Pos tc2 tr2)) =
    sc1 == sc2 && sr1 == sr2 && tc1 == tc2 && tr1 == tr2

buildMove :: String -> Maybe Move
buildMove "" = Nothing
buildMove s = case break (=='-') s of
  (a, '-':b) -> Just (Move (buildPos a) (buildPos b))
  _ -> error "Invalid move format"

i :: Pos -> Int
i pos = 7 - row pos

j :: Pos -> Int
j pos = fromEnum (col pos) - fromEnum 'a'

-- Define the infix operator for incrementing
infixl 6 ^+  -- Set precedence and associativity
(^+) :: Char -> Int -> Char
c ^+ n = chr (ord c + n)

-- Define the infix operator for decrementing
infixl 6 ^-  -- Set precedence and associativity
(^-) :: Char -> Int -> Char
c ^- n = chr (ord c - n)
-- AI for these, I wouldn't have known how to create infix operators otherwise

allowedToMerge :: Cell -> Player -> Board ->  [Cell]
allowedToMerge Pawn Top board = noQueens Pawn (take 4 board) (noDrones board)        -- First four rows
allowedToMerge Pawn Bottom board = noQueens Pawn (drop 4 board) (noDrones board)     -- Last four rows
allowedToMerge Drone Top board = noQueens Drone (take 4 board) []                    -- If Drone, noDrones is []
allowedToMerge Drone Bottom board = noQueens Drone (drop 4 board) []

noDrones :: Board -> [Cell]
noDrones board =
  let noDroneFlag = all (notElem Drone) board
  in [Pawn | noDroneFlag]

noQueens :: Cell -> Board -> [Cell] -> [Cell]
noQueens cell board noDronesList =
  let noQueenFlag = all (notElem Queen) board
  in if cell == Pawn
     then [Drone | noQueenFlag] ++ noDronesList
     else [Pawn | noQueenFlag]

-- ########################################################################################################
-- ################## pawnMoves :: Board -> Player -> Pos -> Maybe Move -> [Move]        ##################
-- ################## - 5 Functional Points                                              ##################
-- ########################################################################################################


pawnMoves :: Board -> Player -> Pos -> Maybe Move -> [Move]
pawnMoves board player pos move
  | (board!! i pos)!! j pos `elem` [Drone, Queen, Empty] = []
  | player == Top && i pos >= 4 = []
  | player == Bottom && i pos <= 3 = []
  | otherwise = pawnCompileMoves 1 board player pos move
  where
    pawnCompileMoves :: Int -> Board -> Player -> Pos -> Maybe Move -> [Move]
    pawnCompileMoves n board player pos move = case (n, player) of
      (1, Top) ->
        let i' = i pos - 1
            j' = j pos + 1
            newMove = Move pos (Pos (col pos ^+ 1) (row pos + 1))
            cellMergeable = (board!! i')!! j' `elem` allowedToMerge Pawn player board
        in if i' >= 0 && j' <= 3 && cellMergeable
           then newMove : pawnCompileMoves 2 board player pos move
           else pawnCompileMoves 2 board player pos move
      (1, Bottom) ->
        let i' = i pos - 1
            j' = j pos + 1
            newMove = Move pos (Pos (col pos ^+ 1) (row pos + 1))
            notReturnMove = maybe True (\m -> pos /= target m || target newMove /= start m) move    -- True is default, when move is Nothing
            cellMergeable = (board!! i')!! j' `elem` allowedToMerge Pawn player board
        in if j' <= 3 && (i' >= 4 && cellMergeable || i' <= 3 && notReturnMove)
           then newMove : pawnCompileMoves 2 board player pos move
           else pawnCompileMoves 2 board player pos move
      (2, Top) ->
        let i' = i pos - 1
            j' = j pos - 1
            newMove = Move pos (Pos (col pos ^- 1) (row pos + 1))
            cellMergeable = (board!! i')!! j' `elem` allowedToMerge Pawn player board
        in if i' >= 0 && j' >= 0 && cellMergeable
           then newMove : pawnCompileMoves 3 board player pos move
           else pawnCompileMoves 3 board player pos move
      (2, Bottom) ->
        let i' = i pos - 1
            j' = j pos - 1
            newMove = Move pos (Pos (col pos ^- 1) (row pos + 1))
            notReturnMove = maybe True (\m -> pos /= target m || target newMove /= start m) move
            cellMergeable = (board!! i')!! j' `elem` allowedToMerge Pawn player board
        in if j' >= 0 && (i' >= 4 && cellMergeable || i' <= 3 && notReturnMove)
           then newMove : pawnCompileMoves 3 board player pos move
           else pawnCompileMoves 3 board player pos move
      (3, Top) ->
        let i' = i pos + 1
            j' = j pos - 1
            newMove = Move pos (Pos (col pos ^- 1) (row pos - 1))
            notReturnMove = maybe True (\m -> pos /= target m || target newMove /= start m) move
            cellMergeable = (board!! i')!! j' `elem` allowedToMerge Pawn player board
        in if j' >= 0 && (i' <= 3 && cellMergeable || i' >= 4 && notReturnMove)
           then newMove : pawnCompileMoves 4 board player pos move
           else pawnCompileMoves 4 board player pos move
      (3, Bottom) ->
        let i' = i pos + 1
            j' = j pos - 1
            newMove = Move pos (Pos (col pos ^- 1) (row pos - 1))
            cellMergeable = (board!! i')!! j' `elem` allowedToMerge Pawn player board
        in if i' <= 7 && j' >= 0 && cellMergeable
           then newMove : pawnCompileMoves 4 board player pos move
           else pawnCompileMoves 4 board player pos move
      (4, Top) ->
        let i' = i pos + 1
            j' = j pos + 1
            newMove = Move pos (Pos (col pos ^+ 1) (row pos - 1))
            notReturnMove = maybe True (\m -> pos /= target m || target newMove /= start m) move
            cellMergeable = (board!! i')!! j' `elem` allowedToMerge Pawn player board
        in ([newMove | j' <= 3 && (i' <= 3 && cellMergeable || i' >= 4 && notReturnMove)])
      (4, Bottom) ->
        let i' = i pos + 1
            j' = j pos + 1
            newMove = Move pos (Pos (col pos ^+ 1) (row pos - 1))
            cellMergeable = (board!! i')!! j' `elem` allowedToMerge Pawn player board
        in ([newMove | i' <= 7 && j' <= 3 && cellMergeable])
{-
pawnMoves :: Board -> Player -> Pos -> Maybe Move -> [Move]
pawnMoves board player pos move = if not (pawnCheckField board player pos move) then []
  else case player of
    Top ->

    Bottom ->
  where
    pawnCheckField :: Board -> Player -> Pos -> Maybe Move -> Bool
    pawnCheckField board player pos move
      | (board!! i pos)!! j pos `elem` [Drone, Queen, Empty] = False
      | player == Top && i pos >= 4 = False
      | player == Bottom && pos <= 3 = False
      | otherwise = True
-}
-- I frankly don't want to explain the above mess of conditions and branchings. Suffice to say, I paid the price for it
-- in testing while trying to achieve full coverage. What is worth elaborating though is that the ordering of moves inspected 
-- corresponds to quadrant ordering. That is to say, 1 is North East, 2 is North West, 3 is South West and 4 is South East.
-- Bear in mind further that a pawn moving onto a space that is occupied by one of the player's own pawns or drones is
-- legitimate, because this would be to create a drone/queen.

-- #######################################################################################################
-- ################## droneMoves :: Board -> Player -> Pos -> Maybe Move -> [Move]      ##################
-- ################## - 5 Functional Points                                             ##################
-- #######################################################################################################

droneMoves :: Board -> Player -> Pos -> Maybe Move -> [Move]
droneMoves _ _ _ _ = []

-- #######################################################################################################
-- ################## queenMoves :: Board -> Player -> Pos -> Maybe Move -> [Move]      ##################
-- ################## - 3 Functional Points                                             ##################
-- #######################################################################################################

queenMoves :: Board -> Player -> Pos -> Maybe Move -> [Move]
queenMoves _ _ _ _ = []

-- Queen's movement is simpler because it cannot 

-- #######################################################################################################
-- ################## makeMove :: Board -> Move -> (Board -> Int)                       ##################
-- ################## - 3 Functional Points                                             ##################
-- #######################################################################################################

makeMove :: Board -> Move -> (Board, Int)
makeMove board _ = (board, 0)

-- #######################################################################################################
-- ################## playerWon :: Board -> Player -> Int -> Int -> Maybe Player        ##################
-- ################## - 3 Functional Points                                             ##################
-- #######################################################################################################

playerWon :: Board -> Player -> Int -> Int -> Maybe Player
playerWon _ _ _ _ = Nothing