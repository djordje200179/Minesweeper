module private Output

open System
open Minesweeper.Board
open Minesweeper.Utils

let private cellRepresentation = function
    | Closed -> '■'
    | Marked -> '⚑'
    | Opened 0 -> ' '
    | Opened n -> char (int '0' + n)

let private printHeader width =
    Seq.init width id
    |> Seq.map ((+)(int '0') >> char)
    |> Seq.toArray
    |> String
    |> printfn " |%s"
    
    String.replicate width "-"
    |> printfn "-+%s"

let private printRow board y =
    (Board.field board)[y, *]
    |> Array.map cellRepresentation
    |> String
    |> printfn "%d|%s" y

let printState board =
    Console.Clear()

    let { Height = height; Width = width } = Board.dimensions board

    printHeader width

    for y in 0..height-1 do
        printRow board y

    printfn "Marks left: %d" (Board.leftMarksCount board)