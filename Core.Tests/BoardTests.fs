module Minesweeper.Core.Tests.BoardTests

open Expecto
open Expecto.Flip
open FsCheck
open FsCheck.FSharp
open Minesweeper.Board
open Minesweeper.Geometry
open Minesweeper.Level
open Minesweeper.MineLayout

let private dimensions = { Height = 1; Width = 2 }

[<Tests>]
let tests =
    testList "Board" [
        testTheory "creates a valid board" Level.all (fun level ->
            Board.create level.Dimensions level.MinesCount
            |> Expect.isOk "Level must be a valid board configuration")

        testCase "rejects invalid board dimensions" (fun _ ->
            let invalid = { Height = 0; Width = 2 }
            Board.create invalid 0
            |> Expect.equal "Dimensions must be positive" (Error (InvalidDimensions invalid)))

        testCase "rejects a negative mine count" (fun _ ->
            Board.create dimensions -1
            |> Expect.equal "Mine count cannot be negative" (Error (InvalidMineCount -1)))

        testCase "rejects a zero mine count" (fun _ ->
            Board.create dimensions 0
            |> Expect.equal "A board needs a mine" (Error (InvalidMineCount 0)))

        testCase "rejects a mine count equal to the board area" (fun _ ->
            Board.create dimensions 2
            |> Expect.equal "A board needs a safe first cell" (Error (InvalidMineCount 2)))

        testCase "rejects a mine count greater than the board area" (fun _ ->
            Board.create dimensions 3
            |> Expect.equal "There cannot be more mines than cells" (Error (InvalidMineCount 3)))

        testCase "a fixed layout can hit a mine on the first reveal" (fun _ ->
            let mine = { Y = 0; X = 0 }
            let board =
                array2D [ [ true; false ] ]
                |> MineLayout.create
                |> Expect.wantOk "Expected a valid layout"
                |> Board.fromLayout

            board
            |> Board.revealCell mine
            |> Expect.equal "The supplied mine should not move" (Error (MineHit mine)))

        testCase "a fixed layout reveals the supplied mine count" (fun _ ->
            let safe = { Y = 0; X = 1 }
            let board =
                array2D [ [ true; false ] ]
                |> MineLayout.create
                |> Expect.wantOk "Expected a valid layout"
                |> Board.fromLayout

            board
            |> Board.revealCell safe
            |> Expect.wantOk "The supplied cell should be safe"
            |> Board.cellAt safe
            |> Expect.equal "The cell should have one neighboring mine" (Revealed 1))

        testCase "flagging a hidden cell places a flag" (fun _ ->
            let first = { Y = 0; X = 0 }

            Board.create dimensions 1
            |> Expect.wantOk "Expected a valid board"
            |> Board.flagCell first
            |> Board.cellAt first
            |> Expect.equal "The cell should be flagged" Flagged)

        testCase "flagging a flagged cell removes the flag" (fun _ ->
            let first = { Y = 0; X = 0 }

            Board.create dimensions 1
            |> Expect.wantOk "Expected a valid board"
            |> Board.flagCell first
            |> Board.flagCell first
            |> Board.cellAt first
            |> Expect.equal "The cell should be hidden" Hidden)

        testCase "revealing a flagged cell changes nothing" (fun _ ->
            let first = { Y = 0; X = 0 }
            let flagged =
                Board.create dimensions 1
                |> Expect.wantOk "Expected a valid board"
                |> Board.flagCell first

            flagged
            |> Board.revealCell first
            |> Expect.equal "A flagged cell cannot be revealed" (Ok flagged))

        testCase "revealing a revealed cell changes nothing" (fun _ ->
            let first = { Y = 0; X = 0 }
            let revealed =
                Board.create dimensions 1
                |> Expect.wantOk "Expected a valid board"
                |> Board.revealCell first
                |> Expect.wantOk "Expected a safe first reveal"

            revealed
            |> Board.revealCell first
            |> Expect.equal "A revealed cell cannot be revealed again" (Ok revealed))

        testCase "flagging a revealed cell changes nothing" (fun _ ->
            let first = { Y = 0; X = 0 }
            let revealed =
                Board.create dimensions 1
                |> Expect.wantOk "Expected a valid board"
                |> Board.revealCell first
                |> Expect.wantOk "Expected a safe first reveal"

            revealed
            |> Board.flagCell first
            |> Expect.equal "A revealed cell cannot be flagged" revealed)

        testCase "revealing a mine returns a mine hit" (fun _ ->
            let first = { Y = 0; X = 0 }
            let mine = { Y = 0; X = 1 }

            Board.create dimensions 1
            |> Expect.wantOk "Expected a valid board"
            |> Board.revealCell first
            |> Expect.wantOk "Expected a safe first reveal"
            |> Board.revealCell mine
            |> Expect.equal "Expected a mine hit" (Error (MineHit mine)))

        testCase "flood fill reveals safe cells up to mines" (fun _ ->
            let dimensions = { Height = 3; Width = 3 }
            let revealed =
                array2D [
                    [ false; false; false ]
                    [ false; false; false ]
                    [ false; false; true ]
                ]
                |> MineLayout.create
                |> Expect.wantOk "Expected a valid layout"
                |> Board.fromLayout
                |> Board.revealCell { Y = 0; X = 0 }
                |> Expect.wantOk "Expected a safe reveal"

            for location in Dimensions.locations dimensions do
                let expected =
                    if location.Y = 2 && location.X = 2 then Hidden
                    elif location.Y >= 1 && location.X >= 1 then Revealed 1
                    else Revealed 0

                revealed
                |> Board.cellAt location
                |> Expect.equal "Cells should show the correct state" expected)

        testCase "flood fill leaves flagged cells untouched" (fun _ ->
            let flagged = { Y = 1; X = 1 }

            array2D [
                [ false; false; false ]
                [ false; false; false ]
                [ false; false; true ]
            ]
            |> MineLayout.create
            |> Expect.wantOk "Expected a valid layout"
            |> Board.fromLayout
            |> Board.flagCell flagged
            |> Board.revealCell { Y = 0; X = 0 }
            |> Expect.wantOk "Expected a safe reveal"
            |> Board.cellAt flagged
            |> Expect.equal "The flag should remain" Flagged)

        testProperty "first reveal is safe" (fun (PositiveInt height) (PositiveInt width) ->
            let dimensions = { Height = (if width = 1 then max 2 height else height); Width = width }
            let inputs =
                gen {
                    let! mineCount = Gen.choose (1, Dimensions.area dimensions - 1)
                    let! y = Gen.choose (0, dimensions.Height - 1)
                    let! x = Gen.choose (0, dimensions.Width - 1)
                    return mineCount, { Y = y; X = x }
                }
                |> Arb.fromGen

            Prop.forAll inputs (fun (mineCount, location) ->
                Board.create dimensions mineCount
                |> Expect.wantOk "Expected a valid board"
                |> Board.revealCell location
                |> Expect.wantOk "First reveal should be safe"
                |> Board.cellAt location
                |> Expect.isCase "Cell should be revealed" <@ Revealed @>))
    ]
