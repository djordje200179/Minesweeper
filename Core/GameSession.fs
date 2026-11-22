module Minesweeper.GameSession

open Minesweeper.State

type GameSession = {
    Board: Board
    History: Board list
}

module GameSession =
    let create board = { Board = board; History = [] }

    let canUndo session = not (List.isEmpty session.History)

    let private updateBoard board session =
        if board = session.Board then session
        else { Board = board; History = session.Board :: session.History }

    let revealCell location session =
        Board.revealCell location session.Board
        |> Result.map (fun board -> updateBoard board session)

    let flagCell location session =
        updateBoard (Board.flagCell location session.Board) session

    let undo session =
        match session.History with
        | board :: history -> Some { Board = board; History = history }
        | [] -> None
