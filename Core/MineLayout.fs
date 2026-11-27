module Minesweeper.MineLayout

open Geometry

type MineLayout = private MineLayout of bool array2d

type MineLayoutConfigurationError =
    | EmptyLayout
    | NonZeroBasedLayout

module MineLayout =
    let create layout =
        if Array2D.length1 layout = 0 || Array2D.length2 layout = 0 then
            Error EmptyLayout
        elif layout.GetLowerBound(0) <> 0 || layout.GetLowerBound(1) <> 0 then
            Error NonZeroBasedLayout
        else
            assert (
                layout
                |> Seq.cast<bool>
                |> Seq.contains true
            )
            assert (
                layout
                |> Seq.cast<bool>
                |> Seq.contains false
            )
            Ok (MineLayout (Array2D.copy layout))

    let dimensions (MineLayout layout) = {
        Width = Array2D.length2 layout
        Height = Array2D.length1 layout
    }

    let hasMine (MineLayout layout) location = layout[location.Y, location.X]

    let generate dimensions minesCount avoidPoint =
        assert (Dimensions.contains dimensions avoidPoint)
        assert (minesCount > 0 && minesCount < Dimensions.area dimensions)

        let mines =
            ([0 .. dimensions.Height - 1], [0 .. dimensions.Width - 1])
            ||> Seq.allPairs
            |> Seq.map (fun (y, x) -> { Y = y; X = x })
            |> Seq.filter ((<>) avoidPoint)
            |> Seq.randomSample minesCount

        let layout = Array2D.zeroCreate dimensions.Height dimensions.Width
        for mine in mines do
            layout[mine.Y, mine.X] <- true
        MineLayout layout

    let countTotalMines (MineLayout layout) =
        layout
        |> Seq.cast<bool>
        |> Seq.filter id
        |> Seq.length

    let countNeighboringMines layout =
        Location.neighbours (dimensions layout)
        >> Seq.filter (hasMine layout)
        >> Seq.length
