module Minesweeper.MineLayout

open System
open Utils

type MineLayout = private MineLayout of bool array2d

module MineLayout =
    let dimensions (MineLayout layout) = {
        Width = Array2D.length2 layout
        Height = Array2D.length1 layout
    }

    let hasMine (MineLayout layout) location = layout[location.Y, location.X]

    let generate dimensions minesCount avoidPoint =
        if not (Dimensions.contains dimensions avoidPoint) then
            invalidArg (nameof avoidPoint) "Must be inside the board."

        let mines =
            Seq.allPairs [0 .. dimensions.Height - 1] [0 .. dimensions.Width - 1]
            |> Seq.map (fun (y, x) -> { Y = y; X = x })
            |> Seq.filter ((<>) avoidPoint)
            |> Seq.randomSample minesCount
            |> Set.ofSeq

        MineLayout (Array2D.init
            dimensions.Height dimensions.Width
            (fun y x -> Set.contains { X = x; Y = y } mines)
        )

    let countTotalMines (MineLayout layout) =
        layout
        |> Seq.cast<bool>
        |> Seq.sumBy Convert.ToInt32

    let countNeighboringMines layout =
        Location.neighbours (dimensions layout)
        >> Seq.map (hasMine layout)
        >> Seq.sumBy Convert.ToInt32
