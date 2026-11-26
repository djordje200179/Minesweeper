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

        testCase "revealing a mine returns a mine hit" (fun _ ->
            let first = { Y = 0; X = 0 }
            let mine = { Y = 0; X = 1 }
            let board = Board.create dimensions 1 |> Flip.Expect.wantOk "Expected a valid board"
            let revealed = Board.revealCell first board |> Flip.Expect.wantOk "Expected a safe first reveal"

            Expect.equal (Board.revealCell mine revealed) (Error (MineHit mine)) "Expected a mine hit")

        testCase "revealing a mine-free board opens all cells" (fun _ ->
            let dimensions = { Height = 3; Width = 3 }
            let board = Board.create dimensions 0 |> Flip.Expect.wantOk "Expected a valid board"
            let revealed = Board.revealCell { Y = 1; X = 1 } board |> Flip.Expect.wantOk "Expected a safe reveal"
            let cells =
                [ for y in 0 .. dimensions.Height - 1 do
                    for x in 0 .. dimensions.Width - 1 do
                        yield Board.cellAt { Y = y; X = x } revealed ]

            Expect.equal cells (List.replicate 9 (Revealed 0)) "Every cell should be revealed")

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
