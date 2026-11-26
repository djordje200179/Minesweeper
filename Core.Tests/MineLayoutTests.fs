module Minesweeper.Core.Tests.MineLayoutTests

open Expecto
open Expecto.Flip
open FsCheck
open FsCheck.FSharp
open Minesweeper.MineLayout
open Minesweeper.Geometry

let private inputs dimensions =
    gen {
        let! mineCount = Gen.choose (0, Dimensions.area dimensions - 1)
        let! y = Gen.choose (0, dimensions.Height - 1)
        let! x = Gen.choose (0, dimensions.Width - 1)
        return mineCount, { Y = y; X = x }
    }
    |> Arb.fromGen

[<Tests>]
let tests =
    testList "MineLayout" [
        testProperty "generation places the requested number of mines" (fun (PositiveInt height) (PositiveInt width) ->
            let dimensions = { Height = height; Width = width }

            Prop.forAll (inputs dimensions) (fun (mineCount, location) ->
                MineLayout.generate dimensions mineCount location
                |> MineLayout.countTotalMines
                |> Expect.equal "Mine count should match" mineCount))

        testProperty "generation avoids the specified location" (fun (PositiveInt height) (PositiveInt width) ->
            let dimensions = { Height = height; Width = width }

            Prop.forAll (inputs dimensions) (fun (mineCount, location) ->
                MineLayout.generate dimensions mineCount location
                |> fun layout -> MineLayout.hasMine layout location
                |> Expect.isFalse "The avoided location should be safe"))

        testCase "counts all neighboring mines" (fun _ ->
            let center = { Y = 1; X = 1 }

            MineLayout.generate { Height = 3; Width = 3 } 8 center
            |> fun layout -> MineLayout.countNeighboringMines layout center
            |> Expect.equal "All eight neighbors should be mines" 8)

        testCase "counts only neighboring mines inside the board" (fun _ ->
            let center = { Y = 1; X = 1 }
            let corner = { Y = 0; X = 0 }

            MineLayout.generate { Height = 3; Width = 3 } 8 center
            |> fun layout -> MineLayout.countNeighboringMines layout corner
            |> Expect.equal "Two neighbors should be mines" 2)
    ]
