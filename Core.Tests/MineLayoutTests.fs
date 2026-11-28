module Minesweeper.Core.Tests.MineLayoutTests

open Expecto
open Expecto.Flip
open FsCheck
open FsCheck.FSharp
open Minesweeper.Grid
open Minesweeper.MineLayout
open Minesweeper.Geometry

let private generationInputs height width =
    let dimensions = { Height = max 2 height; Width = width }

    gen {
        let! mineCount = Gen.choose (1, Dimensions.area dimensions - 1)
        let! y = Gen.choose (0, dimensions.Height - 1)
        let! x = Gen.choose (0, dimensions.Width - 1)
        return dimensions, mineCount, { Y = y; X = x }
    }
    |> Arb.fromGen

[<Tests>]
let tests = testList "MineLayout" [
    testCase "an empty grid is accepted" <| fun _ ->
        let dimensions = { Height = 0; Width = 0 }
        Grid.create dimensions false
        |> Grid.dimensions
        |> Expect.equal "The empty grid should be accepted" dimensions

    testCase "grid conversion copies the input array" <| fun _ ->
        let mines = array2D [ [ true; false ]; [ false; true ] ]
        let layout =
            mines
            |> Grid.ofArray2D
        mines[0, 0] <- false
        mines[0, 1] <- true

        layout
        |> Grid.item { Y = 0; X = 0 }
        |> Expect.isTrue "The original mine should remain"

        layout
        |> Grid.item { Y = 0; X = 1 }
        |> Expect.isFalse "Later changes should not add mines"

    testProperty "generation places the requested number of mines" <| fun (PositiveInt height) (PositiveInt width) ->
        generationInputs height width
        |> Prop.forAll <| fun (dimensions, mineCount, avoidedLocation) ->
            MineLayout.generate dimensions mineCount avoidedLocation
            |> MineLayout.countMines
            |> Expect.equal "Mine count should match" mineCount

    testProperty "generation avoids the specified location" <| fun (PositiveInt height) (PositiveInt width) ->
        generationInputs height width
        |> Prop.forAll <| fun (dimensions, mineCount, avoidedLocation) ->
            MineLayout.generate dimensions mineCount avoidedLocation
            |> Grid.item avoidedLocation
            |> Expect.isFalse "The avoided location should be safe"

    testTheory "counts neighboring mines inside the board" [
        { Y = 1; X = 1 }, 8
        { Y = 0; X = 0 }, 2
    ] <| fun (location, expected) ->
        let center = { Y = 1; X = 1 }
        let layout = MineLayout.generate { Height = 3; Width = 3 } 8 center

        location
        |> MineLayout.countNeighboringMines layout
        |> Expect.equal "Unexpected neighboring mine count" expected
]
