module Minesweeper.Board

open System
open Utils
open Mines

[<Struct>]
type VisibleCell =
    | Closed
    | Marked
    | Opened of int

[<Struct>]
type Board =
    | Uninitialized of dimensions: Dimensions * minesCount: int
    | Initialized of minefield: Minefield * field: VisibleCell array2d

[<Struct>]
type MineOpenedError = MineOpenedError of Location

[<Struct>]
type BoardUnitializedError = BoardUnitializedError

module Board =
    let inline private emptyField dimensions = Array2D.create dimensions.Height dimensions.Width Closed

    let inline create dimensions minesCount = Uninitialized (dimensions, minesCount)

    let dimensions = function
        | Uninitialized (dimensions, _) -> dimensions
        | Initialized (minefield, _) -> Minefield.dimensions minefield

    let getAt location = function
        | Uninitialized (_, _) -> Closed
        | Initialized (_, visibleCells) -> visibleCells[location.Y, location.X]

    let field = function
        | Uninitialized (dimensions, _) -> emptyField dimensions
        | Initialized (_, visibleCells) -> visibleCells

    [<TailCall>]
    let rec openCell location board =
        match board with
        | Uninitialized (dimensions, minesCount) ->
            let minefield = Minefield.generate dimensions minesCount location
            openCell location (Initialized (minefield, (emptyField dimensions)))
        | Initialized (minefield, _) when (Minefield.getAt minefield location).IsMine -> Error (MineOpenedError location)
        | Initialized (minefield, field) ->
            let newField = Array2D.copy field

            let rec openCellRec location =
                newField[location.Y, location.X] <- Opened (Minefield.neighboringMinesCount minefield location)

                if newField[location.Y, location.X] = Opened 0 then
                    location
                    |> Location.neighbours (dimensions board)
                    |> Seq.filter (fun loc -> newField[loc.Y, loc.X] = Closed)
                    |> Seq.iter openCellRec

            openCellRec location
            Ok (Initialized (minefield, newField))

    let markCell location = function
        | Uninitialized (_, _) -> Error BoardUnitializedError
        | Initialized (minefield, visibleCells) ->
            let newVisibleCells = Array2D.copy visibleCells

            let newCell =
                visibleCells[location.Y, location.X]
                |> function
                    | Closed -> Marked
                    | Marked -> Closed
                    | other -> other
            newVisibleCells[location.Y, location.X] <- newCell

            Ok (Initialized (minefield, newVisibleCells))

    let usedMarksCount = function
        | Uninitialized (_, _) -> 0
        | Initialized (_, visibleCells) ->
            visibleCells
            |> Seq.cast<VisibleCell>
            |> Seq.sumBy ((=) Marked >> Convert.ToInt32)

    let closedCellsCount = function
        | Uninitialized (dimensions, _) -> Dimensions.area dimensions
        | Initialized (_, visibleCells) ->
            visibleCells
            |> Seq.cast<VisibleCell>
            |> Seq.sumBy ((=) Closed >> Convert.ToInt32)

    let totalMinesCount = function
        | Uninitialized (_, minesCount) -> minesCount
        | Initialized (minefield, _) -> Minefield.totalMinesCount minefield

    let inline leftMarksCount board = totalMinesCount board - usedMarksCount board
    let inline isCleared board = leftMarksCount board = closedCellsCount board