module Minesweeper.Core.Tests.LocationTests

open Expecto
open Expecto.Flip
open Minesweeper.Geometry

let private assertNeighbours (dimensions, location, expected) () =
    location
    |> Location.neighbours dimensions
    |> Seq.sort
    |> Seq.toList
    |> Expect.equal $"Unexpected neighbours for {location}" expected

[<Tests>]
let tests = testList "Location" [
    testList "neighbours" (
        [
            "center cell", ({ Height = 3; Width = 3 }, { Y = 1; X = 1 }, [
                { Y = 0; X = 0 }; { Y = 0; X = 1 }; { Y = 0; X = 2 }
                { Y = 1; X = 0 }; { Y = 1; X = 2 }
                { Y = 2; X = 0 }; { Y = 2; X = 1 }; { Y = 2; X = 2 }
            ])
            "edge cell", ({ Height = 3; Width = 3 }, { Y = 0; X = 1 }, [
                { Y = 0; X = 0 }; { Y = 0; X = 2 }
                { Y = 1; X = 0 }; { Y = 1; X = 1 }; { Y = 1; X = 2 }
            ])
            "corner cell", ({ Height = 3; Width = 3 }, { Y = 0; X = 0 }, [
                { Y = 0; X = 1 }
                { Y = 1; X = 0 }; { Y = 1; X = 1 }
            ])
            "single-cell board", ({ Height = 1; Width = 1 }, { Y = 0; X = 0 }, [])
            "single-row board", ({ Height = 1; Width = 3 }, { Y = 0; X = 1 }, [
                { Y = 0; X = 0 }; { Y = 0; X = 2 }
            ])
            "single-column board", ({ Height = 3; Width = 1 }, { Y = 1; X = 0 }, [
                { Y = 0; X = 0 }; { Y = 2; X = 0 }
            ])
        ]
        |> testFixture assertNeighbours
        |> Seq.toList
    )
]
