module Minesweeper.Level

open Geometry

type Level = {
    Name: string
    Dimensions: Dimensions
    MinesCount: int
} with
    override this.ToString() = this.Name

module Level =
    let beginner = {
        Name = "Beginner"
        Dimensions = {
            Height = 9
            Width = 9
        }
        MinesCount = 10
    }

    let intermediate = {
        Name = "Intermediate"
        Dimensions = {
            Height = 16
            Width = 16
        }
        MinesCount = 40
    }

    let expert = {
        Name = "Expert"
        Dimensions = {
            Height = 16
            Width = 30
        }
        MinesCount = 99
    }

    let all = [ beginner; intermediate; expert ]
