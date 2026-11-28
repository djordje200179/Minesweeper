module Minesweeper.Core.Tests.GridTests

open Expecto
open Expecto.Flip
open Minesweeper.Board
open Minesweeper.Geometry
open Minesweeper.Grid

[<Tests>]
let tests = testList "Grid" [
    testCase "setting a cell leaves the original grid unchanged" <| fun _ ->
        let location = { Y = 0; X = 1 }
        let grid = Grid.create { Height = 1; Width = 2 } Hidden
        let updated = Grid.set location Flagged grid

        Grid.item location grid
        |> Expect.equal "The original value should be preserved" Hidden
        Grid.item location updated
        |> Expect.equal "The updated value should be returned" Flagged

    testCase "array conversion accepts zero-based arrays" <| fun _ ->
        array2D [ [ true ] ]
        |> Grid.ofArray2D
        |> Grid.item { Y = 0; X = 0 }
        |> Expect.isTrue "The value should be available in the grid"

    testCase "rows create a rectangular grid" <| fun _ ->
        let grid = Grid.ofRows [ [ 0; 1; 2 ]; [ 3; 4; 5 ] ]

        Grid.dimensions grid
        |> Expect.equal "The grid should have the row dimensions" { Height = 2; Width = 3 }
        Grid.item { Y = 1; X = 2 } grid
        |> Expect.equal "The grid should contain the row values" 5

    testCase "setMany applies updates to one copied grid" <| fun _ ->
        let first = { Y = 0; X = 0 }
        let second = { Y = 0; X = 1 }
        let grid = Grid.create { Height = 1; Width = 2 } Hidden
        let updated =
            Grid.setMany [ first, Flagged; second, Revealed 1 ] grid

        Grid.item first updated
        |> Expect.equal "The first value should be updated" Flagged
        Grid.item second updated
        |> Expect.equal "The second value should be updated" (Revealed 1)

    testCase "floodFill updates connected cells without changing the original grid" <| fun _ ->
        let dimensions = { Height = 2; Width = 3 }
        let grid = Grid.ofRows [ [ 0; 1; 0 ]; [ 0; 1; 0 ] ]
        let visit location value =
            if value = 0 then Some (2, Location.neighbours dimensions location)
            else None
        let updated = Grid.floodFill visit { Y = 0; X = 0 } grid

        Grid.item { Y = 1; X = 0 } updated
        |> Expect.equal "A connected cell should be updated" 2
        Grid.item { Y = 1; X = 2 } updated
        |> Expect.equal "A disconnected cell should be unchanged" 0
        Grid.item { Y = 0; X = 0 } grid
        |> Expect.equal "The original grid should be unchanged" 0
]
