module Minesweeper.CLI.Input

open System
open Minesweeper.Geometry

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
            'r', "Reveal", (fun () -> Reveal (readValidLocation isLocationValid))
            'f', "Flag/Unflag", (fun () -> Flag (readValidLocation isLocationValid))
        ]

    availableActions
    |> List.map (fun (key, label, _) -> sprintf "[%c] %s" key label)
    |> String.concat ", "
    |> printf "%s: "

    let choice = Console.ReadKey().KeyChar |> Char.ToLowerInvariant
    printfn ""

    availableActions
    |> List.tryFind (fun (key, _, _) -> key = choice)
    |> function
        | Some (_, _, action) -> action ()
        | None ->
            printfn "Invalid action. Please try again."
            readPlayerAction isLocationValid