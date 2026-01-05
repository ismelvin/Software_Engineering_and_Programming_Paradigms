-- #############################################################################
-- ###### TESTS                                                       ##########
-- #############################################################################

import Test.Hspec

import Board (validateFEN, buildBoard, buildFEN,
              Player(Top, Bottom),
              Cell(Empty, Pawn, Drone, Queen),
              Pos(Pos), startingFEN, startingBoard)

import Logic (Move(Move), pawnMoves, droneMoves, queenMoves, makeMove, playerWon, buildMove)

import Data.Maybe (fromJust)

main :: IO ()
main = hspec $ do
  describe "validateFEN" $ do
    it "test various correct instances" $ do
      validateFEN startingFEN `shouldBe` True
      validateFEN "q3/qdd1/1p2/3q/pp2/pppd//d1q1" `shouldBe` True
      validateFEN "q21/qdd1/1p11/12q/pp11/pppd//d1q1" `shouldBe` True
      validateFEN "pppp/dddd/qqqq/2p1//d12/qpdq/1d1q" `shouldBe` True   -- Wird Basisstring für einige der falschen Fälle
    it "wrong symbol" $ do
      validateFEN "pppp/dddd/qqqq/2p1//d12/qpdq/1.0d1q" `shouldBe` False
      validateFEN "pppp/dddd/qqqq/2p1//d12/qpdq/zd1q" `shouldBe` False
    it "too many cols" $ do
      validateFEN "pppp/dddd/qqqq/2p1//d12/qpdq/1d1qqqqq" `shouldBe` False
      validateFEN "pppp/dddd/qqqq/9p1//d12/qpdq/1d1q" `shouldBe` False
    it "too few cols" $ do
      validateFEN "pppp/dddd/qqqq/2p1//d12/qpdq/1d1" `shouldBe` False
      validateFEN "pppp/dddd/qqqq/p1//d12/qpdq/1d1q" `shouldBe` False
    it "too many rows" $ do
      validateFEN "pppp/dddd/qqqq/2p1//d12/qpdq/1d1q/1d1q" `shouldBe` False
      validateFEN "/////////////" `shouldBe` False
    it "too few rows" $ do
      validateFEN "pppp/dddd/qqqq/2p1//d12/qpdq" `shouldBe` False
      validateFEN "////" `shouldBe` False
    it "empty row has numbers" $ do
      validateFEN "pppp/dddd/qqqq/2p1/13/d12/qpdq/1d1q" `shouldBe` False
      validateFEN "pppp/dddd/qqqq/2p1/4/d12/qpdq/1d1q" `shouldBe` False
  describe "buildBoard" $ do
    it "test various boards" $ do
      buildBoard startingFEN `shouldBe` startingBoard
      buildBoard "q3/qdd1/1p11/12q/pp11/pppd//d1q1" `shouldBe` [[Queen, Empty, Empty, Empty], [Queen, Drone, Drone, Empty], [Empty, Pawn, Empty, Empty], [Empty, Empty, Empty, Queen],
                                                                [Pawn, Pawn, Empty, Empty], [Pawn, Pawn, Pawn, Drone], [Empty, Empty, Empty, Empty], [Drone, Empty, Queen, Empty]]
      buildBoard "pppp/dddd/qqqq/2p1//d12/qpdq/1d1q" `shouldBe` [[Pawn, Pawn, Pawn, Pawn], [Drone, Drone, Drone, Drone], [Queen, Queen, Queen, Queen], [Empty, Empty, Pawn, Empty],
                                                                 [Empty, Empty, Empty, Empty], [Drone, Empty, Empty, Empty], [Queen, Pawn, Drone, Queen], [Empty, Drone, Empty, Queen]]
      buildBoard "/2p1/2p1////1pd1/" `shouldBe` [[Empty,Empty,Empty,Empty], [Empty,Empty,Pawn,Empty], [Empty,Empty,Pawn,Empty], [Empty,Empty,Empty,Empty], [Empty,Empty,Empty,Empty],
                                                 [Empty,Empty,Empty,Empty], [Empty,Pawn,Drone,Empty], [Empty,Empty,Empty,Empty]]
      buildBoard "///////" `shouldBe` [[Empty,Empty,Empty,Empty], [Empty,Empty,Empty,Empty], [Empty,Empty,Empty,Empty], [Empty,Empty,Empty,Empty], [Empty,Empty,Empty,Empty],
                                      [Empty,Empty,Empty,Empty], [Empty,Empty,Empty,Empty], [Empty,Empty,Empty,Empty]]
  describe "buildFEN" $ do
    it "test various strings" $ do
      buildFEN [[Queen, Queen, Drone, Empty], [Queen, Drone, Pawn, Empty], [Drone, Pawn, Pawn, Empty], [Empty, Empty, Empty, Empty],
                [Empty, Empty, Empty, Empty], [Empty, Pawn, Pawn, Drone], [Empty, Pawn, Drone, Queen], [Empty, Drone, Queen, Queen]] `shouldBe` "qqd1/qdp1/dpp1///1ppd/1pdq/1dqq"
      buildFEN [[Queen, Empty, Empty, Empty], [Queen, Drone, Drone, Empty], [Empty, Pawn, Empty, Empty], [Empty, Empty, Empty, Queen],
                [Pawn, Pawn, Empty, Empty], [Pawn, Pawn, Pawn, Drone], [Empty, Empty, Empty, Empty], [Drone, Empty, Queen, Empty]] `shouldBe` "q111/qdd1/1p11/111q/pp11/pppd//d1q1"
      buildFEN [[Pawn, Pawn, Pawn, Pawn], [Drone, Drone, Drone, Drone], [Queen, Queen, Queen, Queen], [Empty, Empty, Pawn, Empty],
                [Empty, Empty, Empty, Empty], [Drone, Empty, Empty, Empty], [Queen, Pawn, Drone, Queen], [Empty, Drone, Empty, Queen]] `shouldBe` "pppp/dddd/qqqq/11p1//d111/qpdq/1d1q"
      buildFEN [[Pawn, Pawn, Pawn, Pawn], [Drone, Drone, Drone, Drone], [Queen, Queen, Queen, Queen], [Empty, Empty, Pawn, Empty],
                [Empty, Empty, Empty, Empty], [Drone, Empty, Empty, Empty], [Queen, Pawn, Drone, Queen], [Empty, Empty, Empty, Empty]] `shouldBe` "pppp/dddd/qqqq/11p1//d111/qpdq/"
  describe "showMoves" $ do
    it "shows move correctly" $ do
      show (fromJust (buildMove "c5-d6")) `shouldBe` "c5-d6"
  describe "buildMoves" $ do
    it "create Nothing move for empty string input" $ do
      buildMove "" `shouldBe` Nothing
  describe "pawnMoves" $ do
    it "invalid field" $ do
      pawnMoves (buildBoard "/2p1/2p1////1pd1/") Top (Pos 'a' 7) (buildMove "a0-b1") `shouldBe` []       -- empty field
      pawnMoves (buildBoard "d3/2p1/2p1////1pd1/") Top (Pos 'a' 7) (buildMove "a0-b1") `shouldBe` []     -- own drone
      pawnMoves (buildBoard "q3/2p1/2p1////1pd1/") Top (Pos 'a' 7) (buildMove "a0-b1") `shouldBe` []     -- own queen
      pawnMoves (buildBoard "/2p1/2p1////1pd1/") Top (Pos 'b' 1) (buildMove "a0-b1") `shouldBe` []       -- enemy pawn; top
      pawnMoves (buildBoard "/2p1/2p1////1pd1/") Bottom (Pos 'c' 6) (buildMove "a0-b1") `shouldBe` []    -- enemy pawn; bottom
    it "Starting position, top player, bottom right pawn" $ do
      pawnMoves startingBoard Top (Pos 'c' 5) Nothing `shouldBe` [fromJust (buildMove "c5-d6"), fromJust (buildMove "c5-b4"), fromJust (buildMove "c5-d4")]
    it "NE, NW, SW, SE: empty and not Rücknahmezug" $ do
      pawnMoves (buildBoard "/2p1/2p1////1pd1/") Top (Pos 'c' 6) (buildMove "a0-b1") `shouldBe`
        [fromJust (buildMove "c6-d7"), fromJust (buildMove "c6-b7"), fromJust (buildMove "c6-b5"), fromJust (buildMove "c6-d5")]
    it "NW, SW: empty. SE: Rücknahmezug. NE cannot merge with drone because of queen" $ do
      pawnMoves (buildBoard "q3/2p1/2pd/2p1///1pd1/") Top (Pos 'c' 4) (buildMove "d3-c4") `shouldBe` [fromJust (buildMove "c4-b5"), fromJust (buildMove "c4-b3")]
    it "NE: blocked (cannot merge with pawn because of drone). NW, SW, SE: out of bounds" $ do
      pawnMoves (buildBoard "/2p1/2p1////1pd1/p3") Bottom (Pos 'a' 0) (buildMove "b7-c6") `shouldBe` []
    it "NE: viable (can merge with pawn because no drones). NW, SW, SE: out of bounds" $ do
      pawnMoves (buildBoard "/2p1/2p1////1pq1/p3") Bottom (Pos 'a' 0) (buildMove "b7-c6") `shouldBe` [fromJust (buildMove "a0-b1")]
    it "NW: Empty. SW: Rücknahmezug. NE, SE: out of bounds" $ do
      pawnMoves (buildBoard "/2p1//3p///1pd1/") Top (Pos 'd' 4) (buildMove "c3-d4") `shouldBe` [fromJust (buildMove "d4-c5")]
    it "Top: NW, NE, SE, SW: merge with pawn" $ do
      pawnMoves (buildBoard "/1ppp/2p1/1p1p///1pd1/") Top (Pos 'c' 5) Nothing `shouldBe` 
        [fromJust (buildMove "c5-d6"), fromJust (buildMove "c5-b6"), fromJust (buildMove "c5-b4"), fromJust (buildMove "c5-d4")]
    it "Top: NW, NE, SE, SW: merge with drone" $ do
      pawnMoves (buildBoard "/1dpd/2p1/1d1d///1pd1/") Top (Pos 'c' 5) Nothing `shouldBe` 
        [fromJust (buildMove "c5-d6"), fromJust (buildMove "c5-b6"), fromJust (buildMove "c5-b4"), fromJust (buildMove "c5-d4")]
    it "Top: NW, NE, SE, SW: unable to merge with pawn because of drone" $ do
      pawnMoves (buildBoard "d3/1ppp/2p1/1p1p///1pd1/") Top (Pos 'c' 5) Nothing `shouldBe` []
    it "Top: NW, NE, SE, SW: unable to merge with drone because of queen" $ do
      pawnMoves (buildBoard "q3/1dpd/2p1/1d1d///1pd1/") Top (Pos 'c' 5) Nothing `shouldBe` []
    it "Bottom: NW, NE, SE, SW: merge with pawn" $ do
      pawnMoves (buildBoard "/2p1/2p1///p1p1/1p2/p1p1") Bottom (Pos 'b' 1) Nothing `shouldBe` 
        [fromJust (buildMove "b1-c2"), fromJust (buildMove "b1-a2"), fromJust (buildMove "b1-a0"), fromJust (buildMove "b1-c0")]
    it "Bottom: NW, NE, SE, SW: merge with drone" $ do
      pawnMoves (buildBoard "/2p1/2p1///d1d1/1pd1/d1d1") Bottom (Pos 'b' 1) Nothing `shouldBe` 
        [fromJust (buildMove "b1-c2"), fromJust (buildMove "b1-a2"), fromJust (buildMove "b1-a0"), fromJust (buildMove "b1-c0")]
    it "Bottom: NW, NE, SE, SW: unable to merge with pawn because of drone" $ do
      pawnMoves (buildBoard "/2p1/2p1//p3/p1p1/1pd1/p1p1") Bottom (Pos 'b' 1) Nothing `shouldBe` []
    it "Bottom: NW, NE, SE, SW: unable to merge with drone because of queen" $ do
      pawnMoves (buildBoard "/2p1/2p1//q3/d1d1/1pd1/d1d1") Bottom (Pos 'b' 1) Nothing `shouldBe` []
    it "NW, SW, SE: empty. NE: Rücknahmezug" $ do
      pawnMoves (buildBoard "/2p1/2p1//1p2//1pd1/") Bottom (Pos 'b' 3) (buildMove "c4-b3") `shouldBe`
        [fromJust (buildMove "b3-a4"), fromJust (buildMove "b3-a2"), fromJust (buildMove "b3-c2")]
    it "Bottom: NE, NW, SW, SE: empty. No global previous move" $ do
      pawnMoves (buildBoard "/2p1/2p1//1p2//1pd1/") Bottom (Pos 'b' 3) Nothing `shouldBe`
        [fromJust (buildMove "b3-c4"), fromJust (buildMove "b3-a4"), fromJust (buildMove "b3-a2"), fromJust (buildMove "b3-c2")]
    it "Top: NE, NW, SW, SE: empty. No global previous move" $ do
      pawnMoves (buildBoard "/2p1/2p1/2p1///1pd1/") Top (Pos 'c' 4) Nothing `shouldBe`
        [fromJust (buildMove "c4-d5"), fromJust (buildMove "c4-b5"), fromJust (buildMove "c4-b3"), fromJust (buildMove "c4-d3")]
  describe "droneMoves" $ do
    it "invalid field" $ do
      droneMoves (buildBoard "/2p1/2p1////1pd1/") Top (Pos 'a' 7) (buildMove "a0-b1") `shouldBe` []         -- empty field
      droneMoves (buildBoard "p3/2p1/2p1////1pd1/") Top (Pos 'a' 7) (buildMove "a0-b1") `shouldBe` []       -- own pawn
      droneMoves (buildBoard "q3/2p1/2p1////1pd1/") Top (Pos 'a' 7) (buildMove "a0-b1") `shouldBe` []       -- own queen
      droneMoves (buildBoard "/2p1/2p1////1pd1/") Top (Pos 'c' 1) (buildMove "a0-b1") `shouldBe` []       -- enemy drone; top
      droneMoves (buildBoard "d3/2p1/2p1////1pd1/") Bottom (Pos 'a' 7) (buildMove "a0-b1") `shouldBe` []    -- enemy drone; bottom
    it "Free E, N, S. Merging W" $ do
      droneMoves (buildBoard "/2p1/2p1////1pd1/") Bottom (Pos 'c' 1) Nothing `shouldBe`
        [fromJust (buildMove "c1-d1"), fromJust (buildMove "c1-c2"), fromJust (buildMove "c1-c3"), fromJust (buildMove "c1-b1"), fromJust (buildMove "c1-c0")]
    it "Attacking N. Blocked W. Merging E. Rücknahmezug N" $ do
      droneMoves (buildBoard "/2p1/2p1//1ddp//1pd1/") Bottom (Pos 'c' 3) (buildMove "c4-c3") `shouldBe`
        [fromJust (buildMove "c3-d3"), fromJust (buildMove "c3-c5"), fromJust (buildMove "c3-c2")]
    it "Blocked E-1. Boundaries N, W. Cannot merge S-2" $ do
      droneMoves (buildBoard "d1qq/2p1/2p1/p3//p3/dpd1/q3") Top (Pos 'a' 7) Nothing `shouldBe`
        [fromJust (buildMove "a7-b7"), fromJust (buildMove "a7-a6"), fromJust (buildMove "a7-a5")]
    it "Attacking S-2. Free N, W. Cannot merge W-1. Boundary E. Rücknahmezug S." $ do
      droneMoves (buildBoard "3q/2p1/2p1/pp1d//3q/1pdd/3p") Top (Pos 'd' 4) (buildMove "d3-d4") `shouldBe`
        [fromJust (buildMove "d4-d5"), fromJust (buildMove "d4-c4"), fromJust (buildMove "d4-d2")]
    it "Free E, W. Merging N, S" $ do
      droneMoves (buildBoard "2p1/2d1/2p1////1pd1/") Top (Pos 'c' 6) Nothing `shouldBe`
        [fromJust (buildMove "c6-d6"), fromJust (buildMove "c6-c7"), fromJust (buildMove "c6-b6"), fromJust (buildMove "c6-c5")]
  describe "queenMoves" $ do
    it "invalid field" $ do
      queenMoves (buildBoard "/2p1/2p1////1pd1/") Top (Pos 'a' 7) (buildMove "a0-b1") `shouldBe` []         -- empty field
      queenMoves (buildBoard "p3/2p1/2p1////1pd1/") Top (Pos 'a' 7) (buildMove "a0-b1") `shouldBe` []       -- own pawn
      queenMoves (buildBoard "d3/2p1/2p1////1pd1/") Top (Pos 'a' 7) (buildMove "a0-b1") `shouldBe` []       -- own drone
      queenMoves (buildBoard "/2p1/2p1//q3//1pd1/") Top (Pos 'a' 3) (buildMove "a0-b1") `shouldBe` []       -- enemy queen; top
      queenMoves (buildBoard "q3/2p1/2p1////1pd1/") Bottom (Pos 'a' 7) (buildMove "a0-b1") `shouldBe` []    -- enemy queen; bottom
    it "Top left. Blocked by borders and own pawn to SW" $ do
      queenMoves (buildBoard "q3/2p1/2p1////1pd1/") Top (Pos 'a' 7) (buildMove "a0-b1")  `shouldBe`
        [fromJust (buildMove "a7-b7"), fromJust (buildMove "a7-c7"), fromJust (buildMove "a7-d7"), fromJust (buildMove "a7-a6"), fromJust (buildMove "a7-a5"),
         fromJust (buildMove "a7-a4"), fromJust (buildMove "a7-a3"), fromJust (buildMove "a7-a2"), fromJust (buildMove "a7-a1"), fromJust (buildMove "a7-a0"),
         fromJust (buildMove "a7-b6")]
    it "Middle. Free on all sides, but one field skipped because Rücknahmezug. Includes attacking move" $ do
      queenMoves (buildBoard "2p1/1qp1//1q2//3d/1pd1/") Top (Pos 'b' 4) (buildMove "b2-b4")  `shouldBe`
        [fromJust (buildMove "b4-c4"), fromJust (buildMove "b4-d4"), fromJust (buildMove "b4-c5"), fromJust (buildMove "b4-d6"), fromJust (buildMove "b4-b5"),
         fromJust (buildMove "b4-a5"), fromJust (buildMove "b4-a4"), fromJust (buildMove "b4-a3"), fromJust (buildMove "b4-b3"), fromJust (buildMove "b4-b1"),
         fromJust (buildMove "b4-c3"), fromJust (buildMove "b4-d2")]
    it "Blocked on all sides except one field E" $ do
      queenMoves (buildBoard "/2p1/2p1//ppp1/qq1d/ppd1/") Bottom (Pos 'b' 2) (buildMove "b7-c6")  `shouldBe` [fromJust (buildMove "b2-c2")]
    it "Queen blocked to the bottom. Attacking N. Rücknahmezug NE" $ do
      queenMoves (buildBoard "/2p1/2p1/1q2//qqd1/ppd1/") Bottom (Pos 'b' 2) (buildMove "d4-b2")  `shouldBe`
        [fromJust (buildMove "b2-c3"), fromJust (buildMove "b2-b3"), fromJust (buildMove "b2-b4"), fromJust (buildMove "b2-a3")]
    it "Queen blocked to the bottom. Attacking N and NE. Rücknahmezug NW" $ do
      queenMoves (buildBoard "/2p1/2p1/3d/1pqp/1ppp//") Bottom (Pos 'c' 3) (buildMove "b4-c3")  `shouldBe`
        [fromJust (buildMove "c3-d4"), fromJust (buildMove "c3-c4"), fromJust (buildMove "c3-c5"), fromJust (buildMove "c3-a5")]
    it "Attacking N and Nw. Blocked E and W-1. Rücknahmezug N. No pawns" $ do
      queenMoves (buildBoard "/2p1/2p1/1q2/d1qd/1qd1//") Bottom (Pos 'c' 3) (buildMove "c4-c3")  `shouldBe`
        [fromJust (buildMove "c3-d4"), fromJust (buildMove "c3-c5"), fromJust (buildMove "c3-b4"), fromJust (buildMove "c3-b3"), fromJust (buildMove "c3-d2")]
    it "Attacking SW-1, S-2. Blocked E, NE, N, NW, W. Rücknahmezug SW" $ do
      queenMoves (buildBoard "/2p1/1ppp/1pqp//d3/1pd1/") Top (Pos 'c' 4) (buildMove "b3-c4")  `shouldBe`
        [fromJust (buildMove "c4-a2"), fromJust (buildMove "c4-c3"), fromJust (buildMove "c4-c2"), fromJust (buildMove "c4-c1"), fromJust (buildMove "c4-d3")]
    it "Attacking S-2, SE-1. Blocked E, NE, N, NW, W. Rücknahmezug SE" $ do
      queenMoves (buildBoard "/2p1/ppp1/pqp1//3d/1pd1/") Top (Pos 'b' 4) (buildMove "c3-b4")  `shouldBe`
        [fromJust (buildMove "b4-a3"), fromJust (buildMove "b4-b3"), fromJust (buildMove "b4-b2"), fromJust (buildMove "b4-b1"), fromJust (buildMove "b4-d2")]
  describe "makeMove" $ do
    -- piece does not cross canal
    it "Queen moves one to the left. Top" $ do
      makeMove (buildBoard "/1qp1/2p1////1pd1/") (fromJust (buildMove "b6-a6")) `shouldBe` (buildBoard "/q1p1/2p1////1pd1/", 0)
    it "Pawn merges with pawn to make drone. Top" $ do
      makeMove (buildBoard "/2p1/1p2////1pd1/") (fromJust (buildMove "b5-c6")) `shouldBe` (buildBoard "/2d1/////1pd1/", 0)
    it "Pawn merges with drone to make queen. Top" $ do
      makeMove (buildBoard "/2p1/1d2////1pd1/") (fromJust (buildMove "c6-b5")) `shouldBe` (buildBoard "//1q2////1pd1/", 0)
    it "Drone merges with pawn to make queen. Bottom" $ do
      makeMove (buildBoard "/2p1/2p1////1pd1/") (fromJust (buildMove "c1-b1")) `shouldBe` (buildBoard "/2p1/2p1////1q2/", 0)
    -- piece crosses canal
    it "Pawn moves onto empty space. Bottom to top" $ do
      makeMove (buildBoard "/2p1/2p1//3p//1pd1/") (fromJust (buildMove "d3-c4")) `shouldBe` (buildBoard "/2p1/2p1/2p1///1pd1/", 0)
    it "Drone attacks pawn. Bottom to top" $ do
      makeMove (buildBoard "/2p1/2p1//2d1//1pd1/") (fromJust (buildMove "c3-c5")) `shouldBe` (buildBoard "/2p1/2d1////1pd1/", 1)
    it "Queen attacks Drone. Top to bottom" $ do
      makeMove (buildBoard "/2p1/2p1/q3///1p1d/") (fromJust (buildMove "a4-d1")) `shouldBe` (buildBoard "/2p1/2p1////1p1q/", 2)
    it "Pawn attacks queen. Top to bottom" $ do
      makeMove (buildBoard "/2p1/2p1/1p2/q3//1pd1/") (fromJust (buildMove "b4-a3")) `shouldBe` (buildBoard "/2p1/2p1//p3//1pd1/", 3)
  describe "playerWon" $ do
    it "Top player empties, top player wins" $ do
      playerWon (buildBoard "//////1q2/3p") Top 13 10 `shouldBe` Just Top
    it "Top player empties, bottom player wins" $ do
      playerWon (buildBoard "//////1q2/3p") Top 13 15 `shouldBe` Just Bottom
    it "Top player empties, tied score, top player wins" $ do
      playerWon (buildBoard "//////1q2/3p") Top 13 13 `shouldBe` Just Top
    it "Board is not empty. Top" $ do
      playerWon (buildBoard "/2p1/2p1////1pd1/") Top 8 10 `shouldBe` Nothing
    it "Board is not empty. Bottom" $ do
      playerWon (buildBoard "/2p1/2p1////1pd1/") Bottom 8 10 `shouldBe` Nothing