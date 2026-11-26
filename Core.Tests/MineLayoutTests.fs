module Minesweeper.Core.Tests.MineLayoutTests

open System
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
        testCase "creates a layout independent of its input array" (fun _ ->
            let mines = array2D [ [ true; false ]; [ false; true ] ]
            let layout = MineLayout.create mines
            mines[0, 0] <- false
            mines[0, 1] <- true

            MineLayout.hasMine layout { Y = 0; X = 0 }
            |> Expect.isTrue "The original mine should remain"
            MineLayout.hasMine layout { Y = 0; X = 1 }
            |> Expect.isFalse "Later changes should not add mines")

        testCase "rejects empty layout dimensions" (fun _ ->
            Expect.throwsT<ArgumentException> "Dimensions must be positive" (fun () ->
                Array2D.zeroCreate<bool> 0 2 |> MineLayout.create |> ignore)
            Expect.throwsT<ArgumentException> "Dimensions must be positive" (fun () ->
                Array2D.zeroCreate<bool> 2 0 |> MineLayout.create |> ignore))

        testCase "rejects non-zero-based arrays" (fun _ ->
            let mines = Array2D.createBased 1 1 1 1 false
            Expect.throwsT<ArgumentException> "Array indices must start at zero" (fun () ->
                MineLayout.create mines |> ignore))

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
