module Minesweeper.Grid

open Geometry

type Grid<'T> = private Grid of 'T array2d

module Grid =
    let init dimensions initializer =
        Array2D.init
            dimensions.Height dimensions.Width
            (fun y x -> initializer { Y = y; X = x })
        |> Grid

    let create dimensions value = init dimensions (fun _ -> value)

    let ofRows rows = Grid (array2D rows)

    let dimensions (Grid cells) = {
        Height = Array2D.length1 cells
        Width = Array2D.length2 cells
    }

    let item location (Grid cells) = cells[location.Y, location.X]

    let set location value (Grid cells) =
        let updated = Array2D.copy cells
        updated[location.Y, location.X] <- value
        Grid updated

    let floodFill visit start (Grid cells) =
        let updated = Array2D.copy cells

        let rec fill = function
            | [] -> ()
            | location :: rest ->
                match visit location updated[location.Y, location.X] with
                | Some (value, next) ->
                    updated[location.Y, location.X] <- value
                    fill (List.ofSeq next @ rest)
                | None -> fill rest

        fill [ start ]
        Grid updated

    let count predicate (Grid cells: 'T Grid) =
        cells
        |> Seq.cast<'T>
        |> Seq.filter predicate
        |> Seq.length
