module Game.Chess.Internal.Board(
  Board(grid, turn, disConf),
  Coord,

  makeCoords, makeBoard,

  hasKingMoved, hasRookMoved, hasPawnDoubled,

  nextTurn,
  flagKingMoved, flagRookMoved,
  flagPawnDoubled, clearPawnDoubled,

  onBoard, getTile,
  isEmpty, isAlly, isOpposing,
  findInBoard, findAllInBoard, findKing,

  colorAt, colorAt',
  typeAt, typeAt',

  setTile, movePiece
) where
import Data.Maybe ( fromJust )
import Data.Vector2
import Game.Chess.Internal.DisplayConfig
import Game.Chess.Internal.Piece
import Data.List
import Control.Monad

data Board = Board {
  grid        :: [Tile],
  turn        :: Color,
  kingMoved   :: (Bool, Bool),
  rookMoved   :: ((Bool, Bool), (Bool, Bool)),
  pawnDoubled :: (Maybe Int, Maybe Int),
  disConf     :: BoardDC
}

------------------------
-- Board Construction --
------------------------

backRankPiece :: Color -> Int -> Tile
backRankPiece c 0 = Just $ Piece c Rook
backRankPiece c 1 = Just $ Piece c Knight
backRankPiece c 2 = Just $ Piece c Bishop
backRankPiece c 3 = Just $ Piece c Queen
backRankPiece c 4 = Just $ Piece c King
backRankPiece c 5 = Just $ Piece c Bishop
backRankPiece c 6 = Just $ Piece c Knight
backRankPiece c 7 = Just $ Piece c Rook
backRankPiece _ _ = Nothing

defaultPiece :: Coord -> Tile
defaultPiece p = case y of
                      0 -> backRankPiece White x
                      1 -> Just $ Piece White Pawn
                      7 -> backRankPiece Black x
                      6 -> Just $ Piece Black Pawn
                      _ -> Nothing
               where (Vector2 x y) = p

makeCoords :: [Coord]
makeCoords = [Vector2 x y |  y <- [0..7], x <- [0..7]]

makeBoard :: BoardDC -> Board
makeBoard dc = Board { grid        = map defaultPiece makeCoords
                     , turn        = White
                     , kingMoved   = (False, False)
                     , rookMoved   = ((False, False), (False, False))
                     , pawnDoubled = (Nothing, Nothing)
                     , disConf     = dc
                     }

---------------------
-- Private Helpers --
---------------------

-- Creates an index into the board grid from a coordinate pair
index :: Coord -> Int
index (Vector2 x y) = x + y * 8

-- Checks whether a coordinate is on the board before generating an index
validIndex :: Coord -> Maybe Int
validIndex p | not $ onBoard p = Nothing
             | otherwise       = Just $ index p

-- Gets a coordinate from an index, inverse of 'index'
indexToCoord :: Int -> Coord
indexToCoord i = Vector2 (mod i 8) (div i 8)

-- Board state data is stored in pairs, get the state corresponding to the correct side
boardColorData :: (a, a) -> Color -> a
boardColorData (d, _) White = d
boardColorData (_, d) Black = d

-- Updates the flag for a rook moving based on the column it is moving from
-- Assumes default starting board
getNewRookFlag :: (Bool, Bool) -> Int -> (Bool, Bool)
getNewRookFlag (f1, f2) x | x == 0    = (True, f2)
                          | x == 8    = (f1, True)
                          | otherwise = (f1, f2)

-- Use a tile predicate to find the index of a tile in the board grid
-- See 'findInBoard' for getting a coordinate
findInGrid :: (Tile -> Bool) -> Int -> [Tile] -> Maybe Int
findInGrid _ _ []     = Nothing
findInGrid f a (x:xs) | f x       = Just a
                      | otherwise = findInGrid f (a+1) xs 

-- Use a tile predicate to find the indexs of all matching tiles in the board grid
-- See 'findAllInBoard' for getting coordinates
findAllInGrid :: (Tile -> Bool) -> Int -> [Tile] -> [Int]
findAllInGrid _ _ []     = []
findAllInGrid f a (x:xs) | f x       = a : rest
                         | otherwise =     rest
                         where rest = findAllInGrid f (a+1) xs

-------------------
-- State Getters --
-------------------

-- Check whether the king of the specified player has moved yet
hasKingMoved :: Board -> Color -> Bool
hasKingMoved b c = boardColorData (kingMoved b) c

-- Check if the rook on a given side has moved yet
hasRookMoved :: Board -> Color -> Int -> Bool
hasRookMoved b c x | x == 0    = d1
                   | x == 8    = d2
                   | otherwise = True
                   where (d1, d2) = boardColorData (rookMoved b) c

-- Check if the last move was the pawn in a given file jumping forward two spaces
hasPawnDoubled :: Board -> Color -> Coord -> Bool
hasPawnDoubled b c p = boardColorData (pawnDoubled b) c == Just (xPos p)

-------------------
-- State Setters --
-------------------

-- Switch the color of the current player
nextTurn :: Board -> Board
nextTurn b = b {turn = switchColor $ turn b}

-- Flag the given player's king as having moved
flagKingMoved :: Color -> Board -> Board
flagKingMoved White b = b {kingMoved = (True, hasKingMoved b Black)}
flagKingMoved Black b = b {kingMoved = (hasKingMoved b White, True)}

-- Flag the given player's rook as having moved
-- Does nothing if the rook hasn't moved out of it's initial file
flagRookMoved :: Color -> Int -> Board -> Board
flagRookMoved c x b | c == White = b {rookMoved = (wf', bf)}
                    | c == Black = b {rookMoved = (wf, bf')}
                    | otherwise  = b
                    where (wf, bf) = rookMoved b
                          wf'      = getNewRookFlag wf x
                          bf'      = getNewRookFlag bf x

-- Flag the given pawn as having just double moved
flagPawnDoubled :: Color -> Int -> Board -> Board
flagPawnDoubled White x b = b {pawnDoubled = (Just x, Nothing)}
flagPawnDoubled Black x b = b {pawnDoubled = (Nothing, Just x)}

-- Clear the pawn double moving information, used when the last move was not a pawn double moving
clearPawnDoubled :: Board -> Board
clearPawnDoubled b =  b {pawnDoubled = (Nothing, Nothing)}

--------------------
-- Piece Checkers --
--------------------

onBoard :: Coord -> Bool
onBoard = inBounds (pure 0) (pure 8)

getTile :: Board -> Coord -> Tile
getTile b p = do p' <- validIndex p
                 join $ grid b !? p'

isEmpty :: Board -> Coord -> Bool
isEmpty b p = getTile b p == Nothing

isAlly :: Board -> Color -> Coord -> Bool
isAlly b c1 p | isEmpty b p = False
              | otherwise   = c1 == c2
              where c2 = colorAt b p

isOpposing :: Board -> Color -> Coord -> Bool
isOpposing b c1 p | isEmpty b p = False
                  | otherwise = c1 /= c2
                  where c2 = colorAt b p

findInBoard :: (Tile -> Bool) -> Board -> Maybe Coord
findInBoard f b = do i <- findInGrid f 0 $ grid b
                     return $ indexToCoord i

findAllInBoard :: (Tile -> Bool) -> Board -> [Coord]
findAllInBoard f b = do map indexToCoord $ findAllInGrid f 0 $ grid b

findKing :: Board -> Color -> Coord
findKing b c = p
             where p = fromJust $ findInBoard (== Just (Piece c King)) b -- Assumes king must be present, should always be safe

colorAt :: Board -> Coord -> Color
colorAt b = tileColor . getTile b

colorAt' :: Board -> Coord -> Maybe Color
colorAt' b = tileColor' . getTile b

typeAt :: Board -> Coord -> PieceType
typeAt b = tileType . getTile b

typeAt' :: Board -> Coord -> Maybe PieceType
typeAt' b = tileType' . getTile b

-------------------
-- Piece Setters --
-------------------

setTile :: Coord -> Tile -> Board -> Board
setTile p t b | not $ onBoard p = b
              | otherwise       = b {grid = (x ++ (t : drop 1 ys))}
              where (x, ys) = splitAt (index p) (grid b)

movePiece :: Coord -> Coord -> Board -> Board
movePiece p1 p2 b = setTile p1 Nothing $ setTile p2 (getTile b p1) b

