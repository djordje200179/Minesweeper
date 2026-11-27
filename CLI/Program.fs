module Minesweeper.CLI.Program

open Minesweeper.Board
open Minesweeper.Geometry
open System
open System.Text
open FsToolkit.ErrorHandling
open Minesweeper.CLI.Output
open Minesweeper.CLI.Input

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

    printfn "Welcome to Minesweeper!"
    let level = readLevel ()

    printfn "Level: %s" level.Name
    printfn "Board: %dx%d with %d mines" 
        level.Dimensions.Width
        level.Dimensions.Height
        level.MinesCount
    printfn ""

    Board.create level.Dimensions level.MinesCount
    |> Result.map runGameLoop
    |> Result.map displayGameResult
    |> Result.teeError displayConfigurationError
    |> Result.isError
    |> Convert.ToInt32