module Game.Chess(
    Coord,
    Board,
    BoardDC(..),

    if', ifJust,

    boardDo, getBoard,
    makeBoard, nextTurn, getTurn,
    isAlly,
    colorAt, getTile,

    chessToCoord,

    defaultDC, selectDC,

    anyMovesLeft, currentlyInCheck,
    makeMove, validMoves
) where

import Game.Chess.Internal.Board ( Board, Coord, makeBoard )
import Game.Chess.Internal.BoardState ( colorAt, getTile, getTurn, nextTurn, boardDo, getBoard, isAlly )
import Game.Chess.Internal.BoardDisplay () -- BoardDisplay contains Show instance for Board
import Game.Chess.Internal.ChessUtils ( chessToCoord, if', ifJust )
import Game.Chess.Internal.DisplayConfig ( BoardDC(..), defaultDC, selectDC )
import Game.Chess.Internal.Move ( anyMovesLeft, currentlyInCheck, makeMove, validMoves )