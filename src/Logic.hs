{-# OPTIONS_GHC -Wno-unrecognised-pragmas #-}
{-# HLINT ignore "Redundant if" #-}
{-# HLINT ignore "Use list literal" #-}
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

allowedToMerge :: Board -> Player -> Cell -> [Cell]
allowedToMerge board player cell =
  let (noPawnFlag, noDroneFlag, noQueenFlag) =
        if player == Top
        then checkCellPresence (take 4 board)
        else checkCellPresence (drop 4 board)
  in case (cell, (noPawnFlag, noDroneFlag, noQueenFlag)) of
       (Pawn, (_, True, _))          -> [Empty, Pawn] -- if there are no drones, you can only merge with a pawn, regardless of whether there are queens or not
       (Pawn, (_, False, True))      -> [Empty, Drone]
       (Pawn, (_, False, False))     -> [Empty]
       (Drone, (_, _, True))         -> [Empty, Pawn]
       (Drone, (_, _, False))        -> [Empty]
       (Empty, (True, True, True))   -> [Empty]       -- for these two, I am sort of unintuitively encoding in the return value what the
       _                             -> []            -- result of the check was. [Empty] means the board is empty, whereas [] means it is not
  where
    checkCellPresence :: Board -> (Bool, Bool, Bool)
    checkCellPresence board = (all (notElem Pawn) board, all (notElem Drone) board, all (notElem Queen) board)
    -- one goes through the board three times, but whatever, it's a small board (16 fields)


{-
allowedToMerge :: Board -> Player -> Cell -> [Cell]
allowedToMerge board Top Pawn = noQueens (take 4 board) Pawn (noDrones board)        -- First four rows
allowedToMerge board Bottom Pawn = noQueens (drop 4 board) Pawn (noDrones board)     -- Last four rows
allowedToMerge board Top Drone = noQueens (take 4 board) Drone [Empty]               -- If Drone, noDrones is []
allowedToMerge board Bottom Drone = noQueens (drop 4 board) Drone [Empty]

noDrones :: Board -> [Cell]
noDrones board =
  let noDroneFlag = all (notElem Drone) board
  in [Pawn | noDroneFlag] ++ [Empty]

noQueens :: Board -> Cell -> [Cell] -> [Cell]
noQueens board cell noDronesList =
  let noQueenFlag = all (notElem Queen) board
  in if cell == Pawn
     then [Drone | noQueenFlag] ++ noDronesList
     else [Pawn | noQueenFlag] ++ noDronesList
-}

checkPosition :: Cell -> Int -> Int -> Board -> Player -> Pos -> Maybe Move -> Int
checkPosition cell i' j' board player pos move =
  let pieceAtPos = (board !! i') !! j'
      newMove = Move pos (Pos (col pos ^+ (j' - j pos)) (7 - i'))
      cellMergeable = pieceAtPos `elem` allowedToMerge board player Drone
  in if i' < 0 || i' > 7 || j' < 0 || j' > 3
      then 4  -- outside of boundaries
      else if maybe False (\m -> pos == target m && target newMove == start m) move
      then 1  -- rücknahmezug
      else if pieceAtPos == Empty
      then 2  -- empty field
      else if (player == Top && i' >= 4) || (player == Bottom && i' <= 3)
      then 3  -- opposition piece
      else if cell == Drone && cellMergeable  -- own piece and drone and mergeable
      then 3
      else 4  -- own piece and queen, or own piece and drone but not mergeable

-- ########################################################################################################
-- ################## pawnMoves :: Board -> Player -> Pos -> Maybe Move -> [Move]        ##################
-- ################## - 5 Functional Points                                              ##################
-- ########################################################################################################

-- For the movement of all the pieces note that there is no possible Rücknahmeangriffszug, because the field
-- a piece left in the prior move must a priori be empty

pawnMoves :: Board -> Player -> Pos -> Maybe Move -> [Move]
pawnMoves board player pos move
  | (board !! i pos) !! j pos `elem` [Drone, Queen, Empty] = []
  | player == Top && i pos >= 4 = []
  | player == Bottom && i pos <= 3 = []
  | otherwise = compileMoves 1 board player pos move
  where
    compileMoves :: Int -> Board -> Player -> Pos -> Maybe Move -> [Move]
    compileMoves n board player pos move = case (n, player) of
      (1, Top) ->
        let i' = i pos - 1
            j' = j pos + 1
            newMove = Move pos (Pos (col pos ^+ 1) (row pos + 1))
            cellMergeable = (board !! i') !! j' `elem` allowedToMerge board player Pawn
        in if i' >= 0 && j' <= 3 && cellMergeable
           then newMove : compileMoves 2 board player pos move
           else compileMoves 2 board player pos move
      (1, Bottom) ->
        let i' = i pos - 1
            j' = j pos + 1
            newMove = Move pos (Pos (col pos ^+ 1) (row pos + 1))
            notReturnMove = maybe True (\m -> pos /= target m || target newMove /= start m) move    -- True is default, when move is Nothing
            cellMergeable = (board !! i') !! j' `elem` allowedToMerge board player Pawn
        in if j' <= 3 && (i' >= 4 && cellMergeable || i' <= 3 && notReturnMove)
           then newMove : compileMoves 2 board player pos move
           else compileMoves 2 board player pos move
      (2, Top) ->
        let i' = i pos - 1
            j' = j pos - 1
            newMove = Move pos (Pos (col pos ^- 1) (row pos + 1))
            cellMergeable = (board !! i') !! j' `elem` allowedToMerge board player Pawn
        in if i' >= 0 && j' >= 0 && cellMergeable
           then newMove : compileMoves 3 board player pos move
           else compileMoves 3 board player pos move
      (2, Bottom) ->
        let i' = i pos - 1
            j' = j pos - 1
            newMove = Move pos (Pos (col pos ^- 1) (row pos + 1))
            notReturnMove = maybe True (\m -> pos /= target m || target newMove /= start m) move
            cellMergeable = (board !! i') !! j' `elem` allowedToMerge board player Pawn
        in if j' >= 0 && (i' >= 4 && cellMergeable || i' <= 3 && notReturnMove)
           then newMove : compileMoves 3 board player pos move
           else compileMoves 3 board player pos move
      (3, Top) ->
        let i' = i pos + 1
            j' = j pos - 1
            newMove = Move pos (Pos (col pos ^- 1) (row pos - 1))
            notReturnMove = maybe True (\m -> pos /= target m || target newMove /= start m) move
            cellMergeable = (board !! i') !! j' `elem` allowedToMerge board player Pawn
        in if j' >= 0 && (i' <= 3 && cellMergeable || i' >= 4 && notReturnMove)
           then newMove : compileMoves 4 board player pos move
           else compileMoves 4 board player pos move
      (3, Bottom) ->
        let i' = i pos + 1
            j' = j pos - 1
            newMove = Move pos (Pos (col pos ^- 1) (row pos - 1))
            cellMergeable = (board !! i') !! j' `elem` allowedToMerge board player Pawn
        in if i' <= 7 && j' >= 0 && cellMergeable
           then newMove : compileMoves 4 board player pos move
           else compileMoves 4 board player pos move
      (4, Top) ->
        let i' = i pos + 1
            j' = j pos + 1
            newMove = Move pos (Pos (col pos ^+ 1) (row pos - 1))
            notReturnMove = maybe True (\m -> pos /= target m || target newMove /= start m) move
            cellMergeable = (board !! i') !! j' `elem` allowedToMerge board player Pawn
        in ([newMove | j' <= 3 && (i' <= 3 && cellMergeable || i' >= 4 && notReturnMove)])
      (4, Bottom) ->
        let i' = i pos + 1
            j' = j pos + 1
            newMove = Move pos (Pos (col pos ^+ 1) (row pos - 1))
            cellMergeable = (board !! i') !! j' `elem` allowedToMerge board player Pawn
        in ([newMove | i' <= 7 && j' <= 3 && cellMergeable])
      (5,_) -> []
-- I frankly don't want to explain the above clusterfuck of conditions and branchings. Suffice to say, I paid the price for it
-- in testing while trying to achieve full coverage. What is worth elaborating though is that the ordering of moves inspected 
-- corresponds to quadrant ordering. That is to say, 1 is North East, 2 is North West, 3 is South West and 4 is South East.
-- Moreover bear in mind that a pawn moving onto a space that is occupied by one of the player's own pawns or drones is
-- legitimate insofar as there are no drone/queen, because this would be to create a drone/queen. The auxiliary function
-- allowedToMerge was written for this purpose, and made general so that it can also be used in droneMoves

-- #######################################################################################################
-- ################## droneMoves :: Board -> Player -> Pos -> Maybe Move -> [Move]      ##################
-- ################## - 5 Functional Points                                             ##################
-- #######################################################################################################

droneMoves :: Board -> Player -> Pos -> Maybe Move -> [Move]
droneMoves board player pos move
  | (board !! i pos) !! j pos `elem` [Pawn, Queen, Empty] = []
  | player == Top && i pos >= 4 = []
  | player == Bottom && i pos <= 3 = []
  | otherwise = compileMoves "E" 1 (i pos) (j pos + 1) board player pos move
  where
    compileMoves :: String -> Int -> Int -> Int -> Board -> Player -> Pos -> Maybe Move -> [Move]
    compileMoves dir moveCount i' j' board player pos move =
      case dir of
        "E" -> let check = checkPosition Drone i' j' board player pos move
                   newMove = Move pos (Pos (col pos ^+ (j' - j pos)) (7 - i'))
               in if moveCount <= range
                   then case check of
                     2 -> newMove : compileMoves "E" (moveCount + 1) i' (j' + 1) board player pos move
                     3 -> newMove : compileMoves "N" 1 (i pos - 1) (j pos) board player pos move
                     4 -> compileMoves "N" 1 (i pos - 1) (j pos) board player pos move
                  else compileMoves "N" 1 (i pos - 1) (j pos) board player pos move
               where
                range = max 1 (findRange 0 "E" (i pos) (j pos + 1) board) -- creating range in 'where' instead of 'let' allows it to be computed only once
        
        "N" -> let check = checkPosition Drone i' j' board player pos move
                   newMove = Move pos (Pos (col pos ^+ (j' - j pos)) (7 - i'))
               in if moveCount <= range
                   then case check of
                     1 -> compileMoves "N" (moveCount + 1) (i' - 1) j' board player pos move
                     2 -> newMove : compileMoves "N" (moveCount + 1) (i' - 1) j' board player pos move
                     3 -> newMove : compileMoves "W" 1 (i pos) (j pos - 1) board player pos move
                     4 -> compileMoves "W" 1 (i pos) (j pos - 1) board player pos move
                 else compileMoves "W" 1 (i pos) (j pos - 1) board player pos move
               where
                range = max 1 (findRange 0 "N" (i pos - 1) (j pos) board)
        
        "W" -> let check = checkPosition Drone i' j' board player pos move
                   newMove = Move pos (Pos (col pos ^+ (j' - j pos)) (7 - i'))
               in if moveCount <= range
                   then case check of
                     2 -> newMove : compileMoves "E" (moveCount + 1) i' (j' - 1) board player pos move
                     3 -> newMove : compileMoves "S" 1 (i pos + 1) (j pos) board player pos move
                     4 -> compileMoves "S" 1 (i pos + 1) (j pos) board player pos move
                  else compileMoves "S" 1 (i pos + 1) (j pos) board player pos move
               where
                range = max 1 (findRange 0 "W" (i pos) (j pos - 1) board)
          
        "S" -> let check = checkPosition Drone i' j' board player pos move
                   newMove = Move pos (Pos (col pos ^+ (j' - j pos)) (7 - i'))
               in if moveCount <= range
                   then case check of
                     1 -> compileMoves "S" (moveCount + 1) (i' + 1) j' board player pos move
                     2 -> newMove : compileMoves "S" (moveCount + 1) (i' + 1) j' board player pos move
                     3 -> newMove : []
                     4 -> []
                  else []
              where
              range = max 1 (findRange 0 "S" (i pos + 1) (j pos) board)
  
    findRange :: Int -> String -> Int -> Int -> Board -> Int
    findRange count dir i' j' board
      | i' < 0 || i' > 7 || j' < 0 || j' > 3 = count
      | otherwise = case dir of
          "E" -> if (board !! i') !! j' == Empty
                 then findRange count dir i' (j' + 1) board
                 else findRange (count + 1) dir i' (j' + 1) board
          "N" -> if (board !! i') !! j' == Empty
                 then findRange count dir (i' - 1) j' board
                 else findRange (count + 1) dir (i' - 1) j' board
          "W" -> if (board !! i') !! j' == Empty
                 then findRange count dir i' (j' - 1) board
                 else findRange (count + 1) dir i' (j' - 1) board
          "S" -> if (board !! i') !! j' == Empty
                 then findRange count dir (i' + 1) j' board
                 else findRange (count + 1) dir (i' + 1) j' board

-- #######################################################################################################
-- ################## queenMoves :: Board -> Player -> Pos -> Maybe Move -> [Move]      ##################
-- ################## - 3 Functional Points                                             ##################
-- #######################################################################################################

queenMoves :: Board -> Player -> Pos -> Maybe Move -> [Move]
queenMoves board player pos move
  | (board !! i pos) !! j pos `elem` [Pawn, Drone, Empty] = []
  | player == Top && i pos >= 4 = []
  | player == Bottom && i pos <= 3 = []
  | otherwise = compileMoves "E" (i pos) (j pos + 1) board player pos move
  where
    compileMoves :: String -> Int -> Int -> Board -> Player -> Pos -> Maybe Move -> [Move]
    compileMoves dir i' j' board player pos move =
      case dir of
        "E" -> let check = checkPosition Queen i' j' board player pos move
               in case check of  -- cannot do Rücknahmezug or attacking move when moving right
                  2 -> Move pos (Pos (col pos ^+ (j' - j pos)) (7 - i')) : compileMoves "E" i' (j' + 1) board player pos move
                  4 -> compileMoves "NE" (i pos - 1) (j pos + 1) board player pos move

        "NE" -> let check = checkPosition Queen i' j' board player pos move
                in case check of
                  1 -> compileMoves "NE" (i' - 1) (j' + 1) board player pos move
                  2 -> Move pos (Pos (col pos ^+ (j' - j pos)) (7 - i')) : compileMoves "NE" (i' - 1) (j' + 1) board player pos move
                  3 -> Move pos (Pos (col pos ^+ (j' - j pos)) (7 - i')) : compileMoves "N" (i pos - 1) (j pos) board player pos move
                  4 -> compileMoves "N" (i pos - 1) (j pos) board player pos move
        
        "N" -> let check = checkPosition Queen i' j' board player pos move
               in case check of
                  1 -> compileMoves "N" (i' - 1) j' board player pos move
                  2 -> Move pos (Pos (col pos ^+ (j' - j pos)) (7 - i')) : compileMoves "N" (i' - 1) j' board player pos move
                  3 -> Move pos (Pos (col pos ^+ (j' - j pos)) (7 - i')) : compileMoves "NW" (i pos - 1) (j pos - 1) board player pos move
                  4 -> compileMoves "NW" (i pos - 1) (j pos - 1) board player pos move
        
        "NW" -> let check = checkPosition Queen i' j' board player pos move
                in case check of
                  1 -> compileMoves "NW" (i' - 1) (j' - 1) board player pos move
                  2 -> Move pos (Pos (col pos ^+ (j' - j pos)) (7 - i')) : compileMoves "NW" (i' - 1) (j' - 1) board player pos move
                  3 -> Move pos (Pos (col pos ^+ (j' - j pos)) (7 - i')) : compileMoves "W" (i pos) (j pos - 1) board player pos move
                  4 -> compileMoves "W" (i pos) (j pos - 1) board player pos move
        
        "W" -> let check = checkPosition Queen i' j' board player pos move
               in case check of    -- cannot do Rücknahmezug or attacking move when moving left
                  2 -> Move pos (Pos (col pos ^+ (j' - j pos)) (7 - i')) : compileMoves "W" i' (j' - 1) board player pos move
                  4 -> compileMoves "SW" (i pos + 1) (j pos - 1) board player pos move
        
        "SW" -> let check = checkPosition Queen i' j' board player pos move
                in case check of
                  1 -> compileMoves "SW" (i' + 1) (j' - 1) board player pos move
                  2 -> Move pos (Pos (col pos ^+ (j' - j pos)) (7 - i')) : compileMoves "SW" (i' + 1) (j' - 1) board player pos move
                  3 -> Move pos (Pos (col pos ^+ (j' - j pos)) (7 - i')) : compileMoves "S" (i pos + 1) (j pos) board player pos move
                  4 -> compileMoves "S" (i pos + 1) (j pos) board player pos move
        
        "S" -> let check = checkPosition Queen i' j' board player pos move
               in case check of
                  1 -> compileMoves "S" (i' + 1) j' board player pos move
                  2 -> Move pos (Pos (col pos ^+ (j' - j pos)) (7 - i')) : compileMoves "S" (i' + 1) j' board player pos move
                  3 -> Move pos (Pos (col pos ^+ (j' - j pos)) (7 - i')) : compileMoves "SE" (i pos + 1) (j pos + 1) board player pos move
                  4 -> compileMoves "SE" (i pos + 1) (j pos + 1) board player pos move
        
        "SE" -> let check = checkPosition Queen i' j' board player pos move
                in case check of
                  1 -> compileMoves "SE" (i' + 1) (j' + 1) board player pos move
                  2 -> Move pos (Pos (col pos ^+ (j' - j pos)) (7 - i')) : compileMoves "SE" (i' + 1) (j' + 1) board player pos move
                  3 -> Move pos (Pos (col pos ^+ (j' - j pos)) (7 - i')) : []
                  4 -> []

-- Now this is a function I can be proud of, though I suppose it was aided by the fact that the Queen's movement is simpler
-- because it cannot merge. While it may look like a mess of conditions, it is still far more elegant in its functionality
-- than pawnMoves. The moves are inspected counterclockwise starting at East. This may not seem intuitive, but it was inspired
-- by the direction of propagation of the angle of a complex function.

-- #######################################################################################################
-- ################## makeMove :: Board -> Move -> (Board -> Int)                       ##################
-- ################## - 3 Functional Points                                             ##################
-- #######################################################################################################

makeMove :: Board -> Move -> (Board, Int)
makeMove board move = 
  let startPos = start move
      targetPos = target move
      iStart = i startPos
      jStart = j startPos
      iTarget = i targetPos
      jTarget = j targetPos
      startPiece = (board !! iStart) !! jStart
      targetPiece = (board !! iTarget) !! jTarget
  in if iStart <= 3 && iTarget <= 3 || iStart >= 4 && iTarget >= 4   -- piece does not cross canal
     then case (startPiece, targetPiece) of
      (cell, Empty) -> let newBoard = (setPiece iTarget jTarget cell . setPiece iStart jStart Empty) board in (newBoard, 0)
      (Pawn, Pawn) -> let newBoard = (setPiece iTarget jTarget Drone . setPiece iStart jStart Empty) board in (newBoard, 0)
      (Pawn, Drone) -> let newBoard = (setPiece iTarget jTarget Queen . setPiece iStart jStart Empty) board in (newBoard, 0)
      (Drone, Pawn) -> let newBoard = (setPiece iTarget jTarget Queen . setPiece iStart jStart Empty) board in (newBoard, 0)
     else case (startPiece, targetPiece) of                           -- piece crosses canal
      (cell, Empty) -> let newBoard = (setPiece iTarget jTarget cell . setPiece iStart jStart Empty) board in (newBoard, 0) 
      (cell, Pawn) -> let newBoard = (setPiece iTarget jTarget cell . setPiece iStart jStart Empty) board in (newBoard, 1)
      (cell, Drone) -> let newBoard = (setPiece iTarget jTarget cell . setPiece iStart jStart Empty) board in (newBoard, 2)
      (cell, Queen) -> let newBoard = (setPiece iTarget jTarget cell . setPiece iStart jStart Empty) board in (newBoard, 3)
  where
    setPiece :: Int -> Int -> Cell -> Board -> Board
    setPiece i j cell board = take i board ++ [take j (board !! i) ++ [cell] ++ drop (j + 1) (board !! i)] ++ drop (i + 1) board

    --setPiece i j cell board = take i board ++ [take j (board !! i) ++ [cell] ++ drop (j + 1) (board !! i)] ++ drop (i + 1) board

-- #######################################################################################################
-- ################## playerWon :: Board -> Player -> Int -> Int -> Maybe Player        ##################
-- ################## - 3 Functional Points                                             ##################
-- #######################################################################################################

playerWon :: Board -> Player -> Int -> Int -> Maybe Player
playerWon board player topScore bottomScore 
  | allowedToMerge board player Empty == [Empty] =   -- abusing this function slightly to also check for me whether the board is empty. Encoded through Empty being the Cell argument
    if topScore > bottomScore then Just Top
    else if topScore < bottomScore then Just Bottom  -- idk if this one can even occur, but doesn't hurt to catch it
    else Just player                                 -- topScore = bottomScore, so winner is player who emptied their field
  | otherwise = Nothing