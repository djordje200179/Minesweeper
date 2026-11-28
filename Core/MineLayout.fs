module Minesweeper.MineLayout

open Geometry
open Grid

type MineLayout = bool Grid

module MineLayout =
    let generate dimensions minesCount avoidPoint =
        assert (Dimensions.contains dimensions avoidPoint)
        assert (minesCount > 0 && minesCount < Dimensions.area dimensions)

        let mines =
            dimensions
            |> Dimensions.locations
            |> Seq.filter ((<>) avoidPoint)
            |> Seq.randomSample minesCount
            |> Set.ofSeq

        Grid.init dimensions (fun location -> Set.contains location mines)

    let countMines = Grid.count id

    let countNeighboringMines location layout =
        location
        |> Location.neighbours (Grid.dimensions layout)
        |> Seq.filter (fun neighbour -> Grid.item neighbour layout)
        |> Seq.length
