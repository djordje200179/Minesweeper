module Minesweeper.GUI.Game.State

open Minesweeper.Board
open Minesweeper.Geometry
open Minesweeper.Level

type GameOutcome =
    | Playing
    | Won
    | Lost of Location

type Game = {
    Board: Board
    Outcome: GameOutcome
    Level: Level
}

let createGame level = {
    Board =
        Board.create level.Dimensions level.MinesCount
        |> Result.defaultWith (failwithf "Invalid game configuration: %A")
    Outcome = Playing
    Level = level
}
