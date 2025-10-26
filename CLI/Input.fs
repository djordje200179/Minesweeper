module private Input

open System
open Minesweeper.Utils

[<TailCall>]
let rec private readRawLocation () =
    printf "Enter location (y x):"
    Console.ReadLine()
    |> _.Split(' ')
    |> Array.map int
    |> function
        | [| y; x |] -> { Y = y; X = x }
        | _ -> 
            printfn "Invalid format."
            readRawLocation ()

[<TailCall>]
let rec private readLocation validityChecker =
    match readRawLocation () with
    | location when validityChecker location -> location
    | _ ->
        printfn "Invalid location."
        readLocation validityChecker

type UserAction =
    | Open of Location
    | Mark of Location
    | Undo

type InputOptions = {
    IsLocationValid: Location -> bool
    CanUndo: bool
    CanMark: bool
}

[<TailCall>]
let rec readAction inputOptions  =
    let possibleActions =
        Seq.empty
        |> Seq.append (Seq.singleton ('o', "open"))
        |> Seq.append (if inputOptions.CanMark then Seq.singleton ('m', "mark") else Seq.empty)
        |> Seq.append (if inputOptions.CanUndo then Seq.singleton ('u', "undo") else Seq.empty)

    possibleActions
    |> Seq.map (fun (k, v) -> sprintf "'%c' for %s" k v)
    |> String.concat ", "
    |> printfn "Enter action (%s): "

    let choice = Console.ReadKey().KeyChar
    printfn ""

    possibleActions
    |> Seq.tryFind (fst >> (=) choice)
    |> Option.map fst
    |> function
        | Some ('o') -> Open (readLocation inputOptions.IsLocationValid)
        | Some ('m') -> Mark (readLocation inputOptions.IsLocationValid)
        | Some ('u') -> Undo
        | _ ->
            printfn "Invalid action."
            readAction inputOptions