module Minesweeper.Core.Tests.GridTests

open Expecto
open Expecto.Flip
open Minesweeper.Board
open Minesweeper.Geometry
open Minesweeper.Grid

[<Tests>]
let tests = testList "Grid" [
    testList "creation" [
        testCase "an empty grid is accepted" <| fun _ ->
            let dimensions = { Height = 0; Width = 0 }
            Grid.create dimensions false
            |> Grid.dimensions
            |> Expect.equal "The empty grid should be accepted" dimensions

        testCase "rows create a rectangular grid" <| fun _ ->
            let grid = Grid.ofRows [ [ 0; 1; 2 ]; [ 3; 4; 5 ] ]

            grid
            |> Grid.dimensions
            |> Expect.equal "The grid should have the row dimensions" { Height = 2; Width = 3 }

            grid
            |> Grid.item { Y = 1; X = 2 }
            |> Expect.equal "The grid should contain the row values" 5
    ]

    testCase "setting a cell leaves the original grid unchanged" <| fun _ ->
        let location = { Y = 0; X = 1 }
        let grid = Grid.create { Height = 1; Width = 2 } Hidden
        let updated = Grid.set location Flagged grid

        grid
        |> Grid.item location
        |> Expect.equal "The original value should be preserved" Hidden

        updated
        |> Grid.item location
        |> Expect.equal "The updated value should be returned" Flagged

        updated
        |> Grid.item { Y = 0; X = 0 }
        |> Expect.equal "Other cells should remain unchanged" Hidden

    testCase "flood fill updates connected cells without changing the original grid" <| fun _ ->
        let dimensions = { Height = 2; Width = 3 }
        let grid = Grid.ofRows [ [ 0; 1; 0 ]; [ 0; 1; 0 ] ]
        let visit location value =
            if value = 0 then Some (2, Location.neighbours dimensions location)
            else None
        let updated = Grid.floodFill visit { Y = 0; X = 0 } grid

        updated
        |> Grid.item { Y = 1; X = 0 }
        |> Expect.equal "A connected cell should be updated" 2

        updated
        |> Grid.item { Y = 1; X = 2 }
        |> Expect.equal "A disconnected cell should be unchanged" 0

        grid
        |> Grid.item { Y = 0; X = 0 }
        |> Expect.equal "The original grid should be unchanged" 0
]
