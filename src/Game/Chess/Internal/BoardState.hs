module Game.Chess.Internal.BoardState(
    nextTurn
) where

import Control.Monad.State.Lazy
import Control.Composition
import Control.Functor.HT (for)
import Data.Tuple.HT
import Game.Chess.Internal.DisplayConfig
import qualified Game.Chess.Internal.Board as Board
import Game.Chess.Internal.Piece 

-------------------
-- State Helpers --
-------------------

type BoardState = State Board.Board

withEmptyReturn :: a  -> ((), a)
withEmptyReturn = (,) ()

raiseAction :: (Board.Board -> Board.Board) -> BoardState ()
raiseAction = state . (withEmptyReturn . )

raiseFunction :: (Board.Board -> a) -> BoardState a
raiseFunction = state . (dup .@ mapFst)

extractParam :: Functor f => f (a -> b) -> a -> f b
extractParam = (&) .@ for

-------------
-- Actions --
-------------

nextTurn :: BoardState ()
nextTurn = raiseAction Board.nextTurn

flagKingMoved :: Color -> BoardState ()
flagKingMoved = raiseAction . Board.flagKingMoved

flagRookMoved :: Color -> Int -> BoardState ()
flagRookMoved = raiseAction .* Board.flagRookMoved

flagPawnDoubled :: Color -> Int -> BoardState ()
flagPawnDoubled = raiseAction .* Board.flagPawnDoubled

clearPawnDoubled :: BoardState ()
clearPawnDoubled = raiseAction Board.clearPawnDoubled

setTile :: Board.Coord -> Tile -> BoardState ()
setTile = raiseAction .* Board.setTile

movePiece :: Board.Coord -> Board.Coord -> BoardState ()
movePiece = raiseAction .* Board.movePiece

---------------
-- Functions --
---------------

getBoard :: BoardState Board.Board
getBoard = raiseFunction id

getTile :: Board.Coord -> BoardState Tile
getTile = extractParam $ raiseFunction Board.getTile

isEmpty :: Board.Coord -> BoardState Bool
isEmpty = extractParam $ raiseFunction Board.isEmpty

isAlly :: Color -> Board.Coord -> BoardState Bool
isAlly = extractParam . (extractParam $ raiseFunction Board.isAlly)

isOpposing :: Color -> Board.Coord -> BoardState Bool
isOpposing = extractParam . (extractParam $ raiseFunction Board.isOpposing)

findInBoard :: (Tile -> Bool) -> BoardState (Maybe Board.Coord)
findInBoard = raiseFunction . Board.findInBoard

findAllInBoard :: (Tile -> Bool) -> BoardState [Board.Coord]
findAllInBoard = raiseFunction . Board.findAllInBoard

findKing :: Color -> BoardState Board.Coord
findKing = extractParam $ raiseFunction Board.findKing

colorAt :: Board.Coord -> BoardState (Maybe Color)
colorAt = extractParam $ raiseFunction Board.colorAt'

typeAt :: Board.Coord -> BoardState (Maybe PieceType)
typeAt = extractParam $ raiseFunction Board.typeAt'

hasKingMoved :: Color -> BoardState (Bool)
hasKingMoved = extractParam $ raiseFunction Board.hasKingMoved

hasRookMoved :: Color -> Int -> BoardState (Bool)
hasRookMoved = extractParam . (extractParam $ raiseFunction Board.hasRookMoved)

hasPawnDoubled :: Color -> Board.Coord -> BoardState (Bool)
hasPawnDoubled = extractParam . (extractParam $ raiseFunction Board.hasPawnDoubled)