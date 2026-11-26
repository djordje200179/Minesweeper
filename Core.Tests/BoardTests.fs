module Minesweeper.Core.Tests.BoardTests

open Expecto
open FsCheck
open FsCheck.FSharp
open Minesweeper.State
open Minesweeper.Utils

let private dimensions = { Height = 1; Width = 2 }

[<Tests>]
let tests =
    testList "Board" [
        testCase "rejects invalid board dimensions" (fun _ ->
            let invalid = { Height = 0; Width = 2 }
            Expect.equal (Board.create invalid 0) (Error (InvalidDimensions invalid)) "Dimensions must be positive")

        testCase "rejects a negative mine count" (fun _ ->
            Expect.equal (Board.create dimensions -1) (Error (InvalidMineCount -1)) "Mine count cannot be negative")

        testCase "rejects a mine count equal to the board area" (fun _ ->
            Expect.equal (Board.create dimensions 2) (Error (InvalidMineCount 2)) "A board needs a safe first cell")

        testProperty "first reveal is safe" (fun (PositiveInt height) (PositiveInt width) ->
            let dimensions = { Height = height; Width = width }
            let inputs =
                gen {
                    let! mineCount = Gen.choose (0, Dimensions.area dimensions - 1)
                    let! y = Gen.choose (0, height - 1)
                    let! x = Gen.choose (0, width - 1)
                    return mineCount, { Y = y; X = x }
                }
                |> Arb.fromGen

            Prop.forAll inputs (fun (mineCount, location) ->
                let board =
                    Board.create dimensions mineCount
                    |> Flip.Expect.wantOk "Expected a valid board"

                match Board.revealCell location board with
                | Ok revealed ->
                    match Board.cellAt location revealed with
                    | Revealed _ -> true
                    | _ -> false
                | Error _ -> false))
    ]
