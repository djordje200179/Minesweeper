module Minesweeper.State

open Utils
open MineLayout

[<Struct>]
type Cell =
    | Hidden
    | Flagged
    | Revealed of neighboringMines: int

type MinePlacement =
    | Pending of minesCount: int
    | Placed of layout: MineLayout

type Board = private {
    Cells: Cell array2d
    Mines: MinePlacement
}

type BoardConfigurationError =
    | InvalidDimensions of Dimensions
    | InvalidMineCount of int

type RevealError =
    | MineHit of Location

module Board =
    let create dimensions minesCount =
        if dimensions.Height <= 0 || dimensions.Width <= 0 then
            Error (InvalidDimensions dimensions)
        elif minesCount < 0 || int64 minesCount >= int64 dimensions.Height * int64 dimensions.Width then
            Error (InvalidMineCount minesCount)
        else
            Ok {
                Cells = Array2D.create dimensions.Height dimensions.Width Hidden
                Mines = Pending minesCount
            }

    let dimensions state = {
        Height = Array2D.length1 state.Cells
        Width = Array2D.length2 state.Cells
    }

    let cellAt location state = state.Cells[location.Y, location.X]

    [<TailCall>]
    let rec revealCell location state =
        match state.Mines with
        | _ when cellAt location state <> Hidden -> Ok state
        | Pending minesCount ->
            let layout = MineLayout.generate (dimensions state) minesCount location
            revealCell location { state with Mines = Placed layout }
        | Placed layout when (MineLayout.hasMine layout location) -> Error (MineHit location)
        | Placed layout ->
            let newCells = Array2D.copy state.Cells

            let rec floodFill location =
                let neighbouringMines = MineLayout.countNeighboringMines layout location

                newCells[location.Y, location.X] <- Revealed neighbouringMines
                if neighbouringMines = 0 then
                    location
                    |> Location.neighbours (dimensions state)
                    |> Seq.filter (fun loc -> newCells[loc.Y, loc.X] = Hidden)
                    |> Seq.iter floodFill

            floodFill location

            Ok { state with Cells = newCells }

    let flagCell location state =
        let newCell =
            state.Cells[location.Y, location.X]
            |> function
                | Hidden -> Flagged
                | Flagged -> Hidden
                | other -> other

        let newCells = Array2D.copy state.Cells
        newCells[location.Y, location.X] <- newCell

        { state with Cells = newCells  }

    let countFlags =
        _.Cells
        >> Seq.cast<Cell>
        >> Seq.sumBy (function
            | Flagged -> 1
            | _ -> 0)

    let countHiddenCells =
        _.Cells
        >> Seq.cast<Cell>
        >> Seq.sumBy (function
            | Hidden -> 1
            | _ -> 0)

    let countMines state =
        match state.Mines with
        | Pending minesCount -> minesCount
        | Placed layout -> MineLayout.countTotalMines layout

    let countAvailableFlags state = countMines state - countFlags state
    let isCleared state = countAvailableFlags state = countHiddenCells state