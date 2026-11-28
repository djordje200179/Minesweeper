module Minesweeper.Core.Tests.BoardTests

open Expecto
open Expecto.Flip
open FsCheck
open FsCheck.FSharp
open Minesweeper.Board
open Minesweeper.Geometry
open Minesweeper.Grid
open Minesweeper.Level
open Minesweeper.MineLayout

let private initialBoard =
    Board.create { Height = 1; Width = 2 } 1
    |> Expect.wantOk "Expected a valid board"

[<Tests>]
let tests = testList "Board" [
    testList "creation" [
        testTheory "creates a valid board" Level.all <| fun level ->
            Board.create level.Dimensions level.MinesCount
            |> Expect.isOk "Level must be a valid board configuration"

        testCase "rejects invalid board dimensions" <| fun _ ->
            let invalid = { Height = 0; Width = 2 }
            Board.create invalid 0
            |> Expect.equal "Dimensions must be positive" (Error (InvalidDimensions invalid))

        testTheory "rejects invalid mine counts" [ -1; 0; 2; 3 ] <| fun mineCount ->
            Board.create { Height = 1; Width = 2 } mineCount
            |> Expect.equal "Invalid mine count should be rejected" (Error (InvalidMineCount mineCount))
    ]

    testList "fixed layouts" [
        testCase "can hit a mine on the first reveal" <| fun _ ->
            let mine = { Y = 0; X = 0 }
            Grid.ofRows [ [ true; false ] ]
            |> Board.fromLayout
            |> Board.revealCell mine
            |> Expect.equal "The supplied mine should not move" (Error (MineHit mine))

        testCase "reveal the supplied mine count" <| fun _ ->
            let safe = { Y = 0; X = 1 }
            Grid.ofRows [ [ true; false ] ]
            |> Board.fromLayout
            |> Board.revealCell safe
            |> Expect.wantOk "The supplied cell should be safe"
            |> Board.cellAt safe
            |> Expect.equal "The cell should have one neighboring mine" (Revealed 1)
    ]

    testList "flagging" [
        testCase "a hidden cell places a flag" <| fun _ ->
            let first = { Y = 0; X = 0 }
            initialBoard
            |> Board.flagCell first
            |> Board.cellAt first
            |> Expect.equal "The cell should be flagged" Flagged

        testCase "a flagged cell removes the flag" <| fun _ ->
            let first = { Y = 0; X = 0 }
            initialBoard
            |> Board.flagCell first
            |> Board.flagCell first
            |> Board.cellAt first
            |> Expect.equal "The cell should be hidden" Hidden

        testCase "a revealed cell cannot be flagged" <| fun _ ->
            let first = { Y = 0; X = 0 }
            let revealed =
                initialBoard
                |> Board.revealCell first
                |> Expect.wantOk "Expected a safe first reveal"

            revealed
            |> Board.flagCell first
            |> Expect.equal "A revealed cell cannot be flagged" revealed
    ]

    testList "revealing" [
        testCase "a flagged cell changes nothing" <| fun _ ->
            let first = { Y = 0; X = 0 }
            let flagged =
                initialBoard
                |> Board.flagCell first

            flagged
            |> Board.revealCell first
            |> Expect.equal "A flagged cell cannot be revealed" (Ok flagged)

        testCase "a revealed cell changes nothing" <| fun _ ->
            let first = { Y = 0; X = 0 }
            let revealed =
                initialBoard
                |> Board.revealCell first
                |> Expect.wantOk "Expected a safe first reveal"

            revealed
            |> Board.revealCell first
            |> Expect.equal "A revealed cell cannot be revealed again" (Ok revealed)

        testCase "a mine returns a mine hit" <| fun _ ->
            let first = { Y = 0; X = 0 }
            let mine = { Y = 0; X = 1 }

            initialBoard
            |> Board.revealCell first
            |> Expect.wantOk "Expected a safe first reveal"
            |> Board.revealCell mine
            |> Expect.equal "Expected a mine hit" (Error (MineHit mine))

        testProperty "first reveal is safe" <| fun (PositiveInt height) (PositiveInt width) ->
            let dimensions = { Height = (if width = 1 then max 2 height else height); Width = width }
            let inputs =
                gen {
                    let! mineCount = Gen.choose (1, Dimensions.area dimensions - 1)
                    let! y = Gen.choose (0, dimensions.Height - 1)
                    let! x = Gen.choose (0, dimensions.Width - 1)
                    return mineCount, { Y = y; X = x }
                }
                |> Arb.fromGen

            inputs
            |> Prop.forAll <| fun (mineCount, location) ->
                Board.create dimensions mineCount
                |> Expect.wantOk "Expected a valid board"
                |> Board.revealCell location
                |> Expect.wantOk "First reveal should be safe"
                |> Board.cellAt location
                |> Expect.isCase "Cell should be revealed" <@ Revealed @>
    ]

    testList "flood fill" [
        testCase "reveals safe cells up to mines" <| fun _ ->
            let revealed =
                Grid.ofRows [
                    [ false; false; false ]
                    [ false; false; false ]
                    [ false; false; true ]
                ]
                |> Board.fromLayout
                |> Board.revealCell { Y = 0; X = 0 }
                |> Expect.wantOk "Expected a safe reveal"

            for location in Dimensions.locations { Height = 3; Width = 3 } do
                let expected =
                    if location.Y = 2 && location.X = 2 then Hidden
                    elif location.Y >= 1 && location.X >= 1 then Revealed 1
                    else Revealed 0

                revealed
                |> Board.cellAt location
                |> Expect.equal $"Unexpected state for {location}" expected

        testCase "leaves flagged cells untouched" <| fun _ ->
            let flagged = { Y = 1; X = 1 }

            Grid.ofRows [
                [ false; false; false ]
                [ false; false; false ]
                [ false; false; true ]
            ]
            |> Board.fromLayout
            |> Board.flagCell flagged
            |> Board.revealCell { Y = 0; X = 0 }
            |> Expect.wantOk "Expected a safe reveal"
            |> Board.cellAt flagged
            |> Expect.equal "The flag should remain" Flagged
    ]
]
