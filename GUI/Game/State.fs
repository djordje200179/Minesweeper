module Minesweeper.GUI.Game.State

open Minesweeper.State
open Minesweeper.Utils

type GameOutcome =
    | Playing
    | Won
    | Lost of Location

type Game = {
    Board: Board
    Outcome: GameOutcome
    History: Board list
}

let createGame () =
    let board =
        Board.create { Height = 9; Width = 9 } 10
        |> Result.defaultWith (fun error -> failwithf "Invalid game configuration: %A" error)

    { Board = board; Outcome = Playing; History = [] }
