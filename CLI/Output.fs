module Minesweeper.CLI.Output

open System
open Minesweeper.Board
open Minesweeper.Geometry

let private cellRepresentation = function
    | Hidden -> '■'
    | Flagged -> '⨯'
    | Revealed 0 -> ' '
    | Revealed n -> char (int '0' + n)

let private printHeader width =
    Seq.init width id
    |> Seq.map (sprintf "%2d")
    |> String.concat " "
    |> printfn "  |%s"
    
    String.replicate (width * 3 - 1) "-"
    |> printfn "--+%s"

let private printRow state y =
    Array.init (Board.dimensions state).Width (fun x ->
        state
        |> Board.cellAt { Y = y; X = x }
        |> cellRepresentation
        |> sprintf "%2c")
    |> String.concat " "
    |> printfn "%2d|%s" y

let printState state =
    Console.Clear()

    let dimensions = Board.dimensions state

    printHeader dimensions.Width
    seq { 0 .. dimensions.Height - 1 }
    |> Seq.iter (printRow state)

    printfn "Marks left: %d" (Board.countAvailableFlags state)