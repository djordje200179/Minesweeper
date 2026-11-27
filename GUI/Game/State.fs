module Minesweeper.GUI.Game.State

open Minesweeper.Board
open Minesweeper.Geometry

type GameOutcome =
    | Playing
    | Won
    | Lost of Location

type Game = {
    Board: Board
    Outcome: GameOutcome
}

let createGame () =
    let board =
        Board.create { Height = 9; Width = 9 } 10
        |> Result.defaultWith (failwithf "Invalid game configuration: %A")

    { Board = board; Outcome = Playing }
