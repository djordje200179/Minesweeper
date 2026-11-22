module Minesweeper.GUI.Game.State

open Minesweeper.State
open Minesweeper.GameSession
open Minesweeper.Utils

type GameOutcome =
    | Playing
    | Won
    | Lost of Location

type Game = {
    Session: GameSession
    Outcome: GameOutcome
}

let createGame () =
    let board =
        Board.create { Height = 9; Width = 9 } 10
        |> Result.defaultWith (fun error -> failwithf "Invalid game configuration: %A" error)

    { Session = GameSession.create board; Outcome = Playing }
