module Minesweeper.Core.Tests.GeometryTests

open Expecto
open Expecto.Flip
open FsCheck
open Minesweeper.Geometry

[<Tests>]
let tests =
    testList "Dimensions" [
        testCase "ofArray2D gets the dimensions of a rectangular array" (fun _ ->
            Array2D.create 2 3 false
            |> Dimensions.ofArray2D
            |> Expect.equal "Height and width should match the array" { Height = 2; Width = 3 })

        testCase "locations enumerate a board in row-major order" (fun _ ->
            { Height = 2; Width = 3 }
            |> Dimensions.locations
            |> Seq.toList
            |> Expect.equal "All locations should be returned in row order" [
                { Y = 0; X = 0 }; { Y = 0; X = 1 }; { Y = 0; X = 2 }
                { Y = 1; X = 0 }; { Y = 1; X = 1 }; { Y = 1; X = 2 }
            ])

        testProperty "locations visit every cell in row-major order" (fun (NonNegativeInt height) (NonNegativeInt width) ->
            let expected = List.init (height * width) (fun i -> { Y = i / width; X = i % width })

            { Height = height; Width = width }
            |> Dimensions.locations
            |> Seq.toList
            |> Expect.equal "Every location should appear once in row order" expected)

        for name, location, expected in [
            "contains the top-left corner", { Y = 0; X = 0 }, true
            "contains the top-right corner", { Y = 0; X = 3 }, true
            "contains the bottom-left corner", { Y = 2; X = 0 }, true
            "contains the bottom-right corner", { Y = 2; X = 3 }, true
            "contains an interior location", { Y = 1; X = 2 }, true
            "excludes a location above the board", { Y = -1; X = 1 }, false
            "excludes a location below the board", { Y = 3; X = 1 }, false
            "excludes a location left of the board", { Y = 1; X = -1 }, false
            "excludes a location right of the board", { Y = 1; X = 4 }, false
        ] do
            testCase name (fun _ ->
                location
                |> Dimensions.contains { Height = 3; Width = 4 }
                |> Expect.equal $"Unexpected containment for {location}" expected)
    ]

[<Tests>]
let locationTests =
    testList "Location" [
        for name, dimensions, location, expected in [
            "neighbours of a center cell", { Height = 3; Width = 3 }, { Y = 1; X = 1 }, [
                { Y = 0; X = 0 }; { Y = 0; X = 1 }; { Y = 0; X = 2 }
                { Y = 1; X = 0 }; { Y = 1; X = 2 }
                { Y = 2; X = 0 }; { Y = 2; X = 1 }; { Y = 2; X = 2 }
            ]
            "neighbours of an edge cell", { Height = 3; Width = 3 }, { Y = 0; X = 1 }, [
                { Y = 0; X = 0 }; { Y = 0; X = 2 }
                { Y = 1; X = 0 }; { Y = 1; X = 1 }; { Y = 1; X = 2 }
            ]
            "neighbours of a corner cell", { Height = 3; Width = 3 }, { Y = 0; X = 0 }, [
                { Y = 0; X = 1 }
                { Y = 1; X = 0 }; { Y = 1; X = 1 }
            ]
            "neighbours on a single-cell board", { Height = 1; Width = 1 }, { Y = 0; X = 0 }, []
            "neighbours on a single-row board", { Height = 1; Width = 3 }, { Y = 0; X = 1 }, [
                { Y = 0; X = 0 }; { Y = 0; X = 2 }
            ]
            "neighbours on a single-column board", { Height = 3; Width = 1 }, { Y = 1; X = 0 }, [
                { Y = 0; X = 0 }; { Y = 2; X = 0 }
            ]
        ] do
            testCase name (fun _ ->
                location
                |> Location.neighbours dimensions
                |> Seq.sort
                |> Seq.toList
                |> Expect.equal $"Unexpected neighbours for {location}" expected)
    ]
