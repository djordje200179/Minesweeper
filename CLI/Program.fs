module Minesweeper.CLI.Program

open Minesweeper.Board
open Minesweeper.Geometry
open System
open System.Text
open FsToolkit.ErrorHandling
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

let private processPlayerAction board = function
    | Reveal location -> Board.revealCell location board
    | Flag location -> Ok (Board.flagCell location board)

[<TailCall>]
let rec private runGameLoop board =
    printState board

    if Board.isCleared board then Ok()
    else
        board
        |> Board.dimensions
        |> Dimensions.contains
        |> readPlayerAction
        |> processPlayerAction board
        // TODO: Revisit the compiler's tail-call warning for Result.bind runGameLoop.
        |> function
            | Ok nextBoard -> runGameLoop nextBoard
            | Error error -> Error error

let private displayConfigurationError = function
    | InvalidDimensions dimensions -> eprintfn "Invalid dimensions %O: both must be positive." dimensions
    | InvalidMineCount count -> eprintfn "Invalid mine count %d: must be between 1 and board area - 1." count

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
    |> Result.map runGameLoop
    |> Result.map displayGameResult
    |> Result.teeError displayConfigurationError
    |> Result.isError
    |> Convert.ToInt32