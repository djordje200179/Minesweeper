module Minesweeper.Board

open Geometry
open Grid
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
    Cells: Cell Grid
    Mines: MinePlacement
}

type BoardConfigurationError =
    | InvalidDimensions of Dimensions
    | InvalidMineCount of int

type RevealError =
    | MineHit of Location

module Board =
    let private hiddenCells dimensions = Grid.create dimensions Hidden

    let fromLayout layout =
        let dimensions = Grid.dimensions layout
        {
            Cells = hiddenCells dimensions
            Mines = Placed layout
        }

    let create dimensions minesCount =
        if dimensions.Height <= 0 || dimensions.Width <= 0 then
            Error (InvalidDimensions dimensions)
        elif minesCount <= 0 || minesCount >= Dimensions.area dimensions then
            Error (InvalidMineCount minesCount)
        else
            Ok {
                Cells = hiddenCells dimensions
                Mines = Pending minesCount
            }

    let dimensions = _.Cells >> Grid.dimensions

    let cellAt location state = Grid.item location state.Cells

    [<TailCall>]
    let rec revealCell location state =
        match state.Mines with
        | _ when not (cellAt location state).IsHidden -> Ok state
        | Pending minesCount ->
            let layout = MineLayout.generate (dimensions state) minesCount location
            revealCell location { state with Mines = Placed layout }
        | Placed layout when Grid.item location layout -> Error (MineHit location)
        | Placed layout ->
            let reveal current = function
                | Hidden ->
                    let neighbouringMines = MineLayout.countNeighboringMines current layout
                    let next =
                        if neighbouringMines = 0 then Location.neighbours (dimensions state) current
                        else Seq.empty
                    Some (Revealed neighbouringMines, next)
                | _ -> None

            Ok { state with Cells = Grid.floodFill reveal location state.Cells }

    let flagCell location state =
        let newCell =
            match cellAt location state with
            | Hidden -> Flagged
            | Flagged -> Hidden
            | other -> other

        { state with Cells = Grid.set location newCell state.Cells }

    let private countCells predicate = _.Cells >> Grid.count predicate

    let countFlags = countCells _.IsFlagged
    let countHiddenCells = countCells _.IsHidden

    let countMines state =
        match state.Mines with
        | Pending minesCount -> minesCount
        | Placed layout -> MineLayout.countMines layout

    let countAvailableFlags state = countMines state - countFlags state
    let isCleared state = countAvailableFlags state = countHiddenCells state