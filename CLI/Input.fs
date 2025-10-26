module Minesweeper.CLI.Input

open System
open Minesweeper.Utils

let private (|ParsedInt|_|): string -> int option =
    Int32.TryParse
    >> function
        | true, int -> Some int
        | _ -> None

let private (|ParsedLocation|_|): string -> Location option =
    _.Split(' ', StringSplitOptions.RemoveEmptyEntries)
    >> function
        | [| ParsedInt y; ParsedInt x |] -> Some { Y = y; X = x }
        | _ -> None

[<TailCall>]
let rec private readLocation () =
    printf "Enter location (y x): "
    match Console.ReadLine() with
    | ParsedLocation location -> location
    | _ -> 
        printfn "Invalid format."
        readLocation ()

[<TailCall>]
let rec private readValidLocation validator =
    let location = readLocation ()
    if validator location then location
    else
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