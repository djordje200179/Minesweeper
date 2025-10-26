module Minesweeper.Utils

open System

[<Struct>]
type Location = 
    { Y: int; X: int }
    override this.ToString() = $"({this.Y}, {this.X})"

[<Struct>]
type Dimensions = 
    { Height: int; Width: int }
    override this.ToString() = $"({this.Height} X {this.Width})"

module Dimensions =
    let inline area dimensions = dimensions.Height * dimensions.Width

    let inline randomLocation (rng: Random) dimensions =
        { Y = rng.Next dimensions.Height; X = rng.Next dimensions.Width }

    let contains dimensions location =
        location.Y >= 0 && location.Y < dimensions.Height &&
        location.X >= 0 && location.X < dimensions.Width

module Location =
    let neighbours dimensions location =
        ([-1; 0; 1], [-1; 0; 1])
        ||> Seq.allPairs
        |> Seq.filter (fun (dy, dx) -> dy <> 0 || dx <> 0)
        |> Seq.map (fun (dy, dx) -> { Y = location.Y + dy; X = location.X + dx })
        |> Seq.filter (Dimensions.contains dimensions)