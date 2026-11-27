module Minesweeper.Board

open Geometry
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
    let fromLayout layout =
        let dimensions = MineLayout.dimensions layout
        {
            Cells = Array2D.create dimensions.Height dimensions.Width Hidden
            Mines = Placed layout
        }

    let create dimensions minesCount =
        if dimensions.Height <= 0 || dimensions.Width <= 0 then
            Error (InvalidDimensions dimensions)
        elif minesCount <= 0 || minesCount >= Dimensions.area dimensions then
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
        | _ when not (cellAt location state).IsHidden -> Ok state
        | Pending minesCount ->
            let layout = MineLayout.generate (dimensions state) minesCount location
            revealCell location { state with Mines = Placed layout }
        | Placed layout when (MineLayout.hasMine layout location) -> Error (MineHit location)
        | Placed layout ->
            let newCells = Array2D.copy state.Cells

            let rec floodFill = function
                | [] -> ()
                | location :: rest when not newCells[location.Y, location.X].IsHidden -> floodFill rest
                | location :: rest ->
                    let neighbouringMines = MineLayout.countNeighboringMines layout location
                    newCells[location.Y, location.X] <- Revealed neighbouringMines

                    if neighbouringMines = 0 then
                        let neighbours =
                            location
                            |> Location.neighbours (dimensions state)
                            |> List.ofSeq
                        floodFill (neighbours @ rest)
                    else
                        floodFill rest

            floodFill [location]

            Ok { state with Cells = newCells }

    let flagCell location state =
        let newCell =
            match state.Cells[location.Y, location.X] with
            | Hidden -> Flagged
            | Flagged -> Hidden
            | other -> other

        let newCells = Array2D.copy state.Cells
        newCells[location.Y, location.X] <- newCell

        { state with Cells = newCells  }

    let countFlags =
        _.Cells
        >> Seq.cast<Cell>
        >> Seq.filter _.IsFlagged
        >> Seq.length

    let countHiddenCells =
        _.Cells
        >> Seq.cast<Cell>
        >> Seq.filter _.IsHidden
        >> Seq.length

    let countMines state =
        match state.Mines with
        | Pending minesCount -> minesCount
        | Placed layout -> MineLayout.countTotalMines layout

    let countAvailableFlags state = countMines state - countFlags state
    let isCleared state = countAvailableFlags state = countHiddenCells state