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
type LazyMinefield =
    | Uninitialized of minesCount: int
    | Initialized of minefield: Minefield

[<Struct>]
type Board = { Field: VisibleCell array2d; Minefield: LazyMinefield }

[<Struct>]
type MineOpenedError = MineOpenedError of Location

module Board =
    let inline create dimensions minesCount =
        { Field = Array2D.create dimensions.Height dimensions.Width Closed
          Minefield = Uninitialized minesCount }

    let dimensions board =
        { Height = Array2D.length1 board.Field; Width = Array2D.length2 board.Field }

    [<TailCall>]
    let rec openCell location board =
        match board.Minefield with
        | Uninitialized minesCount ->
            let minefield = Minefield.generate (dimensions board) minesCount location
            openCell location { board with Minefield = Initialized minefield }
        | Initialized minefield when (Minefield.getAt minefield location).IsMine -> Error (MineOpenedError location)
        | Initialized minefield ->
            let newField = Array2D.copy board.Field

            let rec openCellRec location =
                newField[location.Y, location.X] <- Opened (Minefield.neighboringMinesCount minefield location)

                if newField[location.Y, location.X] = Opened 0 then
                    location
                    |> Location.neighbours (dimensions board)
                    |> Seq.filter (fun loc -> newField[loc.Y, loc.X] = Closed)
                    |> Seq.iter openCellRec

            openCellRec location

            Ok { board with Field = newField }

    let markCell location board =
        let newCell =
            board.Field[location.Y, location.X]
            |> function
                | Closed -> Marked
                | Marked -> Closed
                | other -> other

        let newField = Array2D.copy board.Field
        newField[location.Y, location.X] <- newCell

        { board with Field = newField  }

    let usedMarksCount board =
        board.Field
        |> Seq.cast<VisibleCell>
        |> Seq.sumBy ((=) Marked >> Convert.ToInt32)
            

    let closedCellsCount board =
        board.Field
        |> Seq.cast<VisibleCell>
        |> Seq.sumBy ((=) Closed >> Convert.ToInt32)

    let totalMinesCount board =
        match board.Minefield with
        | Uninitialized minesCount -> minesCount
        | Initialized minefield -> Minefield.totalMinesCount minefield

    let inline leftMarksCount board = totalMinesCount board - usedMarksCount board
    let inline isCleared board = leftMarksCount board = closedCellsCount board