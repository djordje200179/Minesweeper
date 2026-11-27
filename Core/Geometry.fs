module Minesweeper.Geometry

[<Struct>]
type Location = 
    { Y: int; X: int }
    override this.ToString() = $"({this.Y}, {this.X})"

[<Struct>]
type Dimensions = 
    { Height: int; Width: int }
    override this.ToString() = $"({this.Height} X {this.Width})"

module Dimensions =
    let area dimensions = dimensions.Height * dimensions.Width

    let ofArray2D array = {
        Height = Array2D.length1 array
        Width = Array2D.length2 array
    }

    let locations dimensions =
        seq {
            for y in 0 .. dimensions.Height - 1 do
                for x in 0 .. dimensions.Width - 1 do
                    yield { Y = y; X = x }
        }

    let contains dimensions location =
        location.Y >= 0 && location.Y < dimensions.Height &&
        location.X >= 0 && location.X < dimensions.Width

module Location =
    let neighbours dimensions location =
        ([-1; 0; 1], [-1; 0; 1])
        ||> Seq.allPairs
        |> Seq.filter ((<>) (0, 0))
        |> Seq.map (fun (dy, dx) -> { Y = location.Y + dy; X = location.X + dx })
        |> Seq.filter (Dimensions.contains dimensions)