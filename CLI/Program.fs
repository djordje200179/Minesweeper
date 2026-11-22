module Minesweeper.CLI.Program

open Minesweeper.State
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

let private createPlayerActionContext gameState history = {
    IsLocationValid =
        gameState
        |> Board.dimensions
        |> Dimensions.contains

    IsUndoAvailable =
        history
        |> List.isEmpty
        |> not
}

let private processPlayerAction gameState history = function
    | Reveal location ->
        Board.revealCell location gameState
        |> Result.map (fun newState -> newState, (if newState = gameState then history else gameState :: history))
    | Flag location ->
        Ok (Board.flagCell location gameState, gameState :: history)
    | Undo ->
        match history with
        | previousState :: rest -> Ok (previousState, rest)
        | [] -> failwith "No history available"

[<TailCall>]
let rec private runGameLoop history currentState =
    printState currentState

    if Board.isCleared currentState then Ok()
    else
        createPlayerActionContext currentState history
        |> readPlayerAction
        |> processPlayerAction currentState history
        |> Result.bind (fun (newState, newHistory) -> runGameLoop newHistory newState)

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
    |> Result.map (runGameLoop [] >> displayGameResult)
    |> function
        | Ok () -> 0
        | Error error ->
            displayConfigurationError error
            1