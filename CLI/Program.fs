open Minesweeper.Board
open Minesweeper.Utils
open Input
open Output
open System
open System.Text

let minesCount = 10
let dimensions = { Height = 10; Width = 10 }

[<TailCall>]
let rec run (previousBoards: Board list) board =
    printState board

    match Board.leftMarksCount board with
    | 0 -> Ok ()
    | _ ->
        {
            IsLocationValid = Dimensions.contains (Board.dimensions board)
            CanUndo = not previousBoards.IsEmpty
        }
        |> readAction
        |> function
            | Open location -> Board.openCell location board
            | Mark location -> Ok (Board.markCell location board)
            | Undo -> previousBoards |> List.head |> Ok
        |> Result.bind (run (board::previousBoards))

Console.OutputEncoding <- Encoding.UTF8

Board.create dimensions minesCount
|> run []
|> function
    | Ok _ -> printf "You won! You opened all cells without hitting a mine."
    | Error (MineOpenedError location) -> printf "Game over! You opened the mine at %O." location