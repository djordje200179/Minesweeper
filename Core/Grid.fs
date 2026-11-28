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

    let ofArray2D (cells: 'T array2d) =
        assert (cells.GetLowerBound 0 = 0)
        assert (cells.GetLowerBound 1 = 0)
        Array2D.copy cells
        |> Grid

    let dimensions (Grid cells) = Dimensions.ofArray2D cells

    let item location (Grid cells) = cells[location.Y, location.X]

    let setMany updates (Grid cells) =
        let updated = Array2D.copy cells
        for location, value in updates do
            updated[location.Y, location.X] <- value
        Grid updated

    let set location value grid = setMany [ location, value ] grid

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
