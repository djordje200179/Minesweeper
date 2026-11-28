module Minesweeper.CLI.Input

open System
open FsToolkit.ErrorHandling
open Minesweeper.Geometry
open Minesweeper.Level

[<TailCall>]
let rec readLevel () =
    Level.all
    |> List.mapi (fun i level -> sprintf "[%d] %s" (i + 1) level.Name)
    |> String.concat ", "
    |> printf "Choose level %s: "

    let choice = Console.ReadKey().KeyChar
    printfn ""

    match choice with
    | digit when digit >= '1' && digit <= '9' ->
        Level.all
        |> List.tryItem (int (digit - '1'))
        |> function
            | Some level -> level
            | None ->
                printfn "Invalid level."
                readLevel ()
    | _ ->
        printfn "Invalid level."
        readLevel ()

let private (|ParsedInt|_|): string -> int option = Option.tryParse

let private (|ParsedLocation|_|): string -> Location option =
    _.Split(' ', StringSplitOptions.RemoveEmptyEntries)
    >> function
        | [| ParsedInt y; ParsedInt x |] -> Some { Y = y; X = x }
        | _ -> None

[<TailCall>]
let rec private readLocation () =
    printf "Enter location (y x): "
    match Console.ReadLine() with
    | null -> invalidOp "End of input."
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

[<TailCall>]
let rec readPlayerAction isLocationValid =
    let availableActions =
        [
            'r', "Reveal", Reveal
            'f', "Flag/Unflag", Flag
        ]

    availableActions
    |> List.map (fun (key, label, _) -> sprintf "[%c] %s" key label)
    |> String.concat ", "
    |> printf "%s: "

    let choice =
        Console.ReadKey().KeyChar
        |> Char.ToLowerInvariant
    printfn ""

    availableActions
    |> List.tryFind (fun (key, _, _) -> key = choice)
    |> function
        | Some (_, _, action) -> action (readValidLocation isLocationValid)
        | None ->
            printfn "Invalid action. Please try again."
            readPlayerAction isLocationValid