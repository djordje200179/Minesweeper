module private Output

open System
open Minesweeper.Board
open Minesweeper.Utils

let printState board =
    Console.Clear()

    let { Height = height; Width = width } = Board.dimensions board

    Seq.init width id
    |> Seq.map ((+)(int '0') >> char)
    |> Seq.toArray
    |> String
    |> printfn " |%s"
    printfn "-+%s" (String.replicate width "-")

    for y in 0..height-1 do
        Seq.init width (fun x -> Board.getAt { X = x; Y = y } board)
        |> Seq.map (
            function
            | Closed -> '#'
            | Marked -> '+'
            | Opened 0 -> ' '
            | Opened n -> char (int '0' + n)
        )
        |> Seq.toArray
        |> String
        |> printfn "%d|%s" y

    printfn "Marks left: %d" (Board.leftMarksCount board)