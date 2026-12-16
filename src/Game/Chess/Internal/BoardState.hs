module Game.Chess.Internal.BoardState(
    nextTurn
) where

import Control.Monad.State.Lazy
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