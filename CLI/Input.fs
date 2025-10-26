module Minesweeper.CLI.Input

open System
open Minesweeper.Utils

let (|ParsedLocation|InvalidInput|) (input: string) =
    match input.Split(' ', StringSplitOptions.RemoveEmptyEntries) with
    | [| y; x |] when Int32.TryParse(y) |> fst && Int32.TryParse(x) |> fst ->
        ParsedLocation { Y = int y; X = int x }
    | _ -> InvalidInput

[<TailCall>]
let rec private readLocation () =
    printf "Enter location (y x):"
    Console.ReadLine()
    |> function
        | ParsedLocation location -> location
        | InvalidInput -> 
            printfn "Invalid format."
            readLocation ()

[<TailCall>]
let rec private readValidLocation validator =
    match readLocation () with
    | location when validator location -> location
    | _ ->
        printfn "Invalid location."
        readValidLocation validator

type PlayerAction =
    | Reveal of Location
    | Flag of Location
    | Undo

type ActionContext = {
    IsLocationValid: Location -> bool
    IsUndoAvailable: bool
}

[<TailCall>]
let rec readPlayerAction context  =
    let availableActions =
        [ 
            'r', "Reveal"
            'f', "Flag/Unflag"
            if context.IsUndoAvailable then 'u', "Undo"
        ]

    availableActions
    |> List.map (fun (key, action) -> sprintf "[%c] %s" key action)
    |> String.concat ", "
    |> printf "%s: "

    let choice = Console.ReadKey().KeyChar |> Char.ToLowerInvariant
    printfn ""

    availableActions
    |> List.tryFind (fst >> (=) choice)
    |> Option.map fst
    |> function
        | Some ('r') -> Reveal (readValidLocation context.IsLocationValid)
        | Some ('f') -> Flag (readValidLocation context.IsLocationValid)
        | Some ('u') -> Undo
        | _ ->
            printfn "Invalid action. Please try again."
            readPlayerAction context