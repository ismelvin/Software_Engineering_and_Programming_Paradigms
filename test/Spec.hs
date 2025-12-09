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
  describe "pawnMoves" $ do
    it "invalid field" $ do
      pawnMoves (buildBoard "/2p1/2p1////1pd1/") Top (Pos 'a' 7) (buildMove "a0-b1")  `shouldBe` []       -- empty field
      pawnMoves (buildBoard "d3/2p1/2p1////1pd1/") Top (Pos 'a' 7) (buildMove "a0-b1")  `shouldBe` []     -- own drone
      pawnMoves (buildBoard "q3/2p1/2p1////1pd1/") Top (Pos 'a' 7) (buildMove "a0-b1")  `shouldBe` []     -- own queen
      pawnMoves (buildBoard "/2p1/2p1////1pd1/") Top (Pos 'b' 1) (buildMove "a0-b1")  `shouldBe` []       -- enemy pawn; top
      pawnMoves (buildBoard "/2p1/2p1////1pd1/") Bottom (Pos 'c' 6) (buildMove "a0-b1")  `shouldBe` []    -- enemy pawn; bottom
    it "empty all round" $ do
      pawnMoves (buildBoard "/2p1/2p1////1pd1/") Top (Pos 'c' 6) (buildMove "a0-b1") `shouldBe` [fromJust (buildMove "c6-d7"), fromJust (buildMove "c6-b7"), 
                                                                                fromJust (buildMove "c6-b5"), fromJust (buildMove "c6-d5")]