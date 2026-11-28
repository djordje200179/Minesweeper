module Minesweeper.Core.Tests.DimensionsTests

open Expecto
open Expecto.Flip
open FsCheck
open FsCheck.FSharp
open Minesweeper.Geometry

[<Tests>]
let tests = testList "Dimensions" [
    testProperty "locations visit every cell in row-major order" <| fun (NonNegativeInt height) (NonNegativeInt width) ->
        let expected = List.init (height * width) <| fun i -> { Y = i / width; X = i % width }

        { Height = height; Width = width }
        |> Dimensions.locations
        |> Seq.toList
        |> Expect.equal "Every location should appear once in row order" expected

    testList "contains" [
        testProperty "any location inside the board" <| fun (PositiveInt height) (PositiveInt width) ->
            gen {
                let! y = Gen.choose (0, height - 1)
                let! x = Gen.choose (0, width - 1)
                return { Y = y; X = x }
            }
            |> Arb.fromGen
            |> Prop.forAll <| fun location ->
                location
                |> Dimensions.contains { Height = height; Width = width }
                |> Expect.isTrue $"{location} should be inside the board"

        testTheory "excludes locations outside the board" [
            { Y = -1; X = 1 }
            { Y = 3; X = 1 }
            { Y = 1; X = -1 }
            { Y = 1; X = 4 }
        ] <| fun location ->
            location
            |> Dimensions.contains { Height = 3; Width = 4 }
            |> Expect.isFalse $"{location} should be outside the board"
    ]
]
