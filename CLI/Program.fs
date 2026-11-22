module Minesweeper.CLI.Program

open Minesweeper.State
open Minesweeper.GameSession
open Minesweeper.Utils
open System
open System.Text
open Minesweeper.CLI.Output
open Minesweeper.CLI.Input

type GameConfig = {
    MineCount: int
    Dimensions: Dimensions
}

let defaultConfig = {
    MineCount = 10
    Dimensions = { Height = 10; Width = 10 }
}

let private createPlayerActionContext session = {
    IsLocationValid =
        session.Board
        |> Board.dimensions
        |> Dimensions.contains

    IsUndoAvailable = GameSession.canUndo session
}

let private processPlayerAction session = function
    | Reveal location ->
        GameSession.revealCell location session
    | Flag location ->
        Ok (GameSession.flagCell location session)
    | Undo ->
        match GameSession.undo session with
        | Some previous -> Ok previous
        | None -> failwith "No history available"

[<TailCall>]
let rec private runGameLoop session =
    let board = session.Board
    printState board

    if Board.isCleared board then Ok()
    else
        createPlayerActionContext session
        |> readPlayerAction
        |> processPlayerAction session
        |> Result.bind runGameLoop

let private displayConfigurationError = function
    | InvalidDimensions dimensions -> eprintfn "Invalid dimensions %O: both must be positive." dimensions
    | InvalidMineCount count -> eprintfn "Invalid mine count %d: must be between 0 and board area - 1." count

let private displayGameResult = function
    | Ok () -> printfn "Congratulations! You've cleared the minefield!"
    | Error (MineHit location) -> printfn "Boom! You hit a mine at %O. Game over!" location

[<EntryPoint>]
let main _ =
    Console.OutputEncoding <- Encoding.UTF8

    let config = defaultConfig

    printfn "Welcome to Minesweeper!"
    printfn "Board: %dx%d with %d mines" 
        config.Dimensions.Width
        config.Dimensions.Height
        config.MineCount
    printfn ""

    Board.create config.Dimensions config.MineCount
    |> Result.map GameSession.create
    |> Result.map runGameLoop
    |> Result.map displayGameResult
    |> function
        | Ok () -> 0
        | Error error ->
            displayConfigurationError error
            1