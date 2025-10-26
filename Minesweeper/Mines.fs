module Minesweeper.Mines

open System
open Utils

[<Struct>]
type MinefieldCell = Empty | Mine

[<Struct>]
type Minefield = Minefield of MinefieldCell array2d

module Minefield =
    let inline dimensions (Minefield minefield) = 
        { Width = Array2D.length2 minefield; Height = Array2D.length1 minefield }

    let inline getAt (Minefield minefield) location = minefield[location.Y, location.X]

    let generate dimensions minesCount avoidPoint =
        let rng = Random()

        let mines =
            Seq.initInfinite (fun _ -> Dimensions.randomLocation rng dimensions)
            |> Seq.filter ((<>) avoidPoint)
            |> Seq.distinct
            |> Seq.take minesCount
            |> Set.ofSeq

        Minefield (Array2D.init dimensions.Height dimensions.Width (fun y x ->
            if Set.contains { X = x; Y = y } mines
            then Mine
            else Empty
        ))

    let totalMinesCount (Minefield minefield) =
        minefield
        |> Seq.cast<MinefieldCell>
        |> Seq.sumBy ((=) Mine >> Convert.ToInt32)

    let neighboringMinesCount minefield location =
        let dimensions = dimensions minefield

        location
        |> Location.neighbours dimensions
        |> Seq.map (getAt minefield)
        |> Seq.sumBy ((=) Mine >> Convert.ToInt32)
