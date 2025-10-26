module Minesweeper.MineLayout

open System
open Utils

[<Struct>]
type MineLayout = MineLayout of bool array2d

module MineLayout =
    let inline dimensions (MineLayout layout) = { 
        Width = Array2D.length2 layout
        Height = Array2D.length1 layout
    }

    let inline hasMine (MineLayout layout) location = layout[location.Y, location.X]

    let generate dimensions minesCount avoidPoint =
        let rng = Random()

        let mines =
            Seq.initInfinite (fun _ -> Dimensions.randomLocation rng dimensions)
            |> Seq.filter ((<>) avoidPoint)
            |> Seq.distinct
            |> Seq.take minesCount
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
