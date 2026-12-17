module Game.Chess.Internal.BoardState(
    boardDo,

    nextTurn,
    setTile, movePiece,

    flagKingMoved, flagRookMoved,
    flagPawnDoubled, clearPawnDoubled,
    
    getBoard, getTurn,

    isEmpty, isOpposing, isAlly,

    findInBoard, findAllInBoard, findKing,

    getTile,
    typeAt, colorAt,

    hasKingMoved, hasRookMoved,
    hasPawnDoubled
) where

import Control.Monad.State.Lazy
import Control.Composition
import Control.Functor.HT (for)
import qualified Game.Chess.Internal.Board as Bd
import Game.Chess.Internal.Piece 
import Data.Bifunctor (first)

-------------------
-- State Helpers --
-------------------

type Board = Bd.Board
type Coord = Bd.Coord
type BoardState = State Board

withEmptyReturn :: a  -> ((), a)
withEmptyReturn = (,) ()

raiseAction :: (Board -> Board) -> BoardState ()
raiseAction = state . (withEmptyReturn . )

raiseFunction :: (Board -> a) -> BoardState a
raiseFunction = state . (dup .@ first)

extractParam :: Functor f => f (a -> b) -> a -> f b
extractParam = (&) .@ for

boardDo :: BoardState a -> Board -> a
boardDo = evalState

-------------
-- Actions --
-------------

nextTurn :: BoardState ()
nextTurn = raiseAction Bd.nextTurn

flagKingMoved :: Color -> BoardState ()
flagKingMoved = raiseAction . Bd.flagKingMoved

flagRookMoved :: Color -> Int -> BoardState ()
flagRookMoved = raiseAction .* Bd.flagRookMoved

flagPawnDoubled :: Color -> Int -> BoardState ()
flagPawnDoubled = raiseAction .* Bd.flagPawnDoubled

clearPawnDoubled :: BoardState ()
clearPawnDoubled = raiseAction Bd.clearPawnDoubled

setTile :: Coord -> Tile -> BoardState ()
setTile = raiseAction .* Bd.setTile

movePiece :: Coord -> Coord -> BoardState ()
movePiece = raiseAction .* Bd.movePiece

---------------
-- Functions --
---------------

getBoard :: BoardState Board
getBoard = raiseFunction id

getTurn :: BoardState Color
getTurn = raiseFunction Bd.turn

getTile :: Coord -> BoardState Tile
getTile = extractParam $ raiseFunction Bd.getTile

isEmpty :: Coord -> BoardState Bool
isEmpty = extractParam $ raiseFunction Bd.isEmpty

isAlly :: Color -> Coord -> BoardState Bool
isAlly = extractParam . (extractParam $ raiseFunction Bd.isAlly)

isOpposing :: Color -> Coord -> BoardState Bool
isOpposing = extractParam . (extractParam $ raiseFunction Bd.isOpposing)

findInBoard :: (Tile -> Bool) -> BoardState (Maybe Coord)
findInBoard = raiseFunction . Bd.findInBoard

findAllInBoard :: (Tile -> Bool) -> BoardState [Coord]
findAllInBoard = raiseFunction . Bd.findAllInBoard

findKing :: Color -> BoardState Coord
findKing = extractParam $ raiseFunction Bd.findKing

colorAt :: Coord -> BoardState (Maybe Color)
colorAt = extractParam $ raiseFunction Bd.colorAt'

typeAt :: Coord -> BoardState (Maybe PieceType)
typeAt = extractParam $ raiseFunction Bd.typeAt'

hasKingMoved :: Color -> BoardState (Bool)
hasKingMoved = extractParam $ raiseFunction Bd.hasKingMoved

hasRookMoved :: Color -> Int -> BoardState (Bool)
hasRookMoved = extractParam . (extractParam $ raiseFunction Bd.hasRookMoved)

hasPawnDoubled :: Color -> Coord -> BoardState (Bool)
hasPawnDoubled = extractParam . (extractParam $ raiseFunction Bd.hasPawnDoubled)