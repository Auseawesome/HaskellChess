module Game.Chess.Internal.BoardState(
    nextTurn
) where

import Control.Monad.State.Lazy
import Control.Composition
import Game.Chess.Internal.DisplayConfig
import qualified Game.Chess.Internal.Board as Board
import Game.Chess.Internal.Piece 

withEmptyReturn :: a  -> ((), a)
withEmptyReturn = (,) ()

raiseAction :: (Board.Board -> Board.Board) -> State Board.Board ()
raiseAction = state . (withEmptyReturn . )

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