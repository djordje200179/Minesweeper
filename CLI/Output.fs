module Minesweeper.CLI.Output

open System
open Minesweeper.State
open Minesweeper.Utils

let private cellRepresentation = function
    | Hidden -> '■'
    | Flagged -> '⨯'
    | Revealed 0 -> ' '
    | Revealed n -> char (int '0' + n)

let private printHeader width =
    Seq.init width id
    |> Seq.map ((+)(int '0') >> char)
    |> Seq.toArray
    |> String
    |> printfn " |%s"
    
    String.replicate width "-"
    |> printfn "-+%s"

let private printRow state y =
    state.Cells[y, *]
    |> Array.map cellRepresentation
    |> String
    |> printfn "%d|%s" y

let printState state =
    Console.Clear()

    let { Height = height; Width = width } = Board.dimensions state

    printHeader width

    for y in 0..height-1 do
        printRow state y

    printfn "Marks left: %d" (Board.countAvailableFlags state)