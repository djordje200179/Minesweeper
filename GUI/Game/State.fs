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

let createGame level =
    let board =
        Board.create level.Dimensions level.MinesCount
        |> Result.defaultWith (failwithf "Invalid game configuration: %A")

    { Board = board; Outcome = Playing; Level = level }
