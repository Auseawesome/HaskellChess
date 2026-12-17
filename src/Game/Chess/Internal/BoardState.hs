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

withEmptyReturn :: a  -> ((), a)
withEmptyReturn = (,) ()

raiseAction :: (Board.Board -> Board.Board) -> State Board.Board ()
raiseAction = state . (withEmptyReturn . )

raiseFunction :: (Board.Board -> a) -> State Board.Board a
raiseFunction = state . (dup .@ mapFst)

extractParam :: Functor f => f (a -> b) -> a -> f b
extractParam = (&) .@ for

-------------
-- Actions --
-------------

nextTurn :: State Board.Board ()
nextTurn = raiseAction Board.nextTurn

flagKingMoved :: Color -> State Board.Board ()
flagKingMoved = raiseAction . Board.flagKingMoved

flagRookMoved :: Color -> Int -> State Board.Board ()
flagRookMoved = raiseAction .* Board.flagRookMoved

flagPawnDoubled :: Color -> Int -> State Board.Board ()
flagPawnDoubled = raiseAction .* Board.flagPawnDoubled

clearPawnDoubled :: State Board.Board ()
clearPawnDoubled = raiseAction Board.clearPawnDoubled

setTile :: Board.Coord -> Tile -> State Board.Board ()
setTile = raiseAction .* Board.setTile

movePiece :: Board.Coord -> Board.Coord -> State Board.Board ()
movePiece = raiseAction .* Board.movePiece

---------------
-- Functions --
---------------

getBoard :: State Board.Board Board.Board
getBoard = raiseFunction id

getTile :: Board.Coord -> State Board.Board Tile
getTile = extractParam $ raiseFunction Board.getTile

isEmpty :: Board.Coord -> State Board.Board Bool
isEmpty = extractParam $ raiseFunction Board.isEmpty

isAlly :: Color -> Board.Coord -> State Board.Board Bool
isAlly = extractParam . (extractParam $ raiseFunction Board.isAlly)

isOpposing :: Color -> Board.Coord -> State Board.Board Bool
isOpposing = extractParam . (extractParam $ raiseFunction Board.isOpposing)

findInBoard :: (Tile -> Bool) -> State Board.Board (Maybe Board.Coord)
findInBoard = raiseFunction . Board.findInBoard

findAllInBoard :: (Tile -> Bool) -> State Board.Board [Board.Coord]
findAllInBoard = raiseFunction . Board.findAllInBoard

findKing :: Color -> State Board.Board Board.Coord
findKing = extractParam $ raiseFunction Board.findKing