module Minesweeper.Core.Tests.MineLayoutTests

open Expecto
open Expecto.Flip
open FsCheck
open FsCheck.FSharp
open Minesweeper.MineLayout
open Minesweeper.Geometry

let private inputs dimensions =
    gen {
        let! mineCount = Gen.choose (1, Dimensions.area dimensions - 1)
        let! y = Gen.choose (0, dimensions.Height - 1)
        let! x = Gen.choose (0, dimensions.Width - 1)
        return mineCount, { Y = y; X = x }
    }
    |> Arb.fromGen

[<Tests>]
let tests =
    testList "MineLayout" [
        testCase "creates a layout independent of its input array" (fun _ ->
            let mines = array2D [ [ true; false ]; [ false; true ] ]
            let layout =
                MineLayout.create mines
                |> Expect.wantOk "Expected a valid layout"
            mines[0, 0] <- false
            mines[0, 1] <- true

            MineLayout.hasMine layout { Y = 0; X = 0 }
            |> Expect.isTrue "The original mine should remain"
            MineLayout.hasMine layout { Y = 0; X = 1 }
            |> Expect.isFalse "Later changes should not add mines")

        testCase "rejects an empty layout height" (fun _ ->
            Array2D.zeroCreate 0 2
            |> MineLayout.create
            |> Expect.equal "Height must be positive" (Error EmptyLayout))

        testCase "rejects an empty layout width" (fun _ ->
            Array2D.zeroCreate 2 0
            |> MineLayout.create
            |> Expect.equal "Width must be positive" (Error EmptyLayout))

        testCase "rejects non-zero-based arrays" (fun _ ->
            Array2D.createBased 1 1 1 1 false
            |> MineLayout.create
            |> Expect.equal "Array indices must start at zero" (Error NonZeroBasedLayout))

        testProperty "generation places the requested number of mines" (fun (PositiveInt height) (PositiveInt width) ->
            let dimensions = { Height = max 2 height; Width = width }

            Prop.forAll (inputs dimensions) (fun (mineCount, location) ->
                MineLayout.generate dimensions mineCount location
                |> MineLayout.countTotalMines
                |> Expect.equal "Mine count should match" mineCount))

        testProperty "generation avoids the specified location" (fun (PositiveInt height) (PositiveInt width) ->
            let dimensions = { Height = max 2 height; Width = width }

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
