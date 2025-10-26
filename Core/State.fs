module Minesweeper.State

open System
open Utils
open MineLayout

[<Struct>]
type Cell =
    | Hidden
    | Flagged
    | Revealed of neighboringMines: int

[<Struct>]
type MinePlacement =
    | Pending of minesCount: int
    | Placed of layout: MineLayout

[<Struct>]
type Board = { 
    Cells: Cell array2d
    Mines: MinePlacement
}

[<Struct>]
type RevealError =
    | MineHit of Location

module Board =
    let inline create dimensions minesCount =
        { Cells = Array2D.create dimensions.Height dimensions.Width Hidden
          Mines = Pending minesCount }

    let dimensions state =
        { Height = Array2D.length1 state.Cells; Width = Array2D.length2 state.Cells }

    [<TailCall>]
    let rec revealCell location state =
        match state.Mines with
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

    let countFlags state =
        state.Cells
        |> Seq.cast<Cell>
        |> Seq.sumBy ((=) Flagged >> Convert.ToInt32)

    let countHiddenCells state =
        state.Cells
        |> Seq.cast<Cell>
        |> Seq.sumBy ((=) Hidden >> Convert.ToInt32)

    let countMines state =
        match state.Mines with
        | Pending minesCount -> minesCount
        | Placed layout -> MineLayout.countTotalMines layout

    let inline countAvailableFlags state = countMines state - countFlags state
    let inline isCleared state = countAvailableFlags state = countHiddenCells state