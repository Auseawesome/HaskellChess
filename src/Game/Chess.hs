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

import Board ( Coord, colorAt, getTile, makeBoard, nextTurn, Board(turn) )
import BoardDisplay () -- BoardDisplay contains Show instance for Board
import ChessUtils ( chessToCoord, if', ifJust )
import DisplayConfig ( BoardDC(..), defaultDC, selectDC )
import Move ( anyMovesLeft, currentlyInCheck, makeMove, validMoves )