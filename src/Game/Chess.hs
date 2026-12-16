module Game.Chess(
    Coord,
    Board(turn),
    BoardDC(..),

    if', ifJust,

    makeBoard, nextTurn,
    colorAt, getTile,

    chessToCoord,

    defaultDC, selectDC,

    anyMovesLeft, currentlyInCheck,
    makeMove, validMoves
) where

import Game.Chess.Internal.Board ( Coord, colorAt, getTile, makeBoard, nextTurn, Board(turn) )
import Game.Chess.Internal.BoardDisplay () -- BoardDisplay contains Show instance for Board
import Game.Chess.Internal.ChessUtils ( chessToCoord, if', ifJust )
import Game.Chess.Internal.DisplayConfig ( BoardDC(..), defaultDC, selectDC )
import Game.Chess.Internal.Move ( anyMovesLeft, currentlyInCheck, makeMove, validMoves )