module Minesweeper.Core.Tests.GameSessionTests

open Expecto
open Expecto.Flip
open Minesweeper.GameSession
open Minesweeper.State
open Minesweeper.Utils

let private reveal location session =
    GameSession.revealCell location session
    |> Expect.wantOk "Expected a safe reveal"

let private first = { Y = 0; X = 0 }
let private second = { Y = 0; X = 1 }
let private dimensions = { Height = 1; Width = 2 }

let private newSession () =
    Board.create dimensions 1
    |> Expect.wantOk "Expected a valid board"
    |> GameSession.create

[<Tests>]
let tests =
    testList "GameSession" [
        testCase "flagging places a flag" (fun _ ->
            let flagged =
                newSession ()
                |> GameSession.flagCell first
            Board.cellAt first flagged.Board
            |> Expect.equal "Flag is placed" Flagged)

        testCase "flagging a flagged cell removes the flag" (fun _ ->
            let unflagged =
                newSession ()
                |> GameSession.flagCell first
                |> GameSession.flagCell first
            Board.cellAt first unflagged.Board
            |> Expect.equal "Flag is removed" Hidden)

        testCase "undoing an unflag restores the flag" (fun _ ->
            let flagged =
                newSession ()
                |> GameSession.flagCell first
            flagged
            |> GameSession.flagCell first
            |> GameSession.undo
            |> Expect.equal "Undo restores the flag" (Some flagged))

        testCase "undoing a flag restores the original board" (fun _ ->
            let initial = newSession ()
            initial
            |> GameSession.flagCell first
            |> GameSession.undo
            |> Expect.equal "Undo restores the original board" (Some initial))

        testCase "a new game cannot be undone" (fun _ ->
            newSession ()
            |> GameSession.canUndo
            |> Expect.isFalse "A new game has no history")

        testCase "flagging enables undo" (fun _ ->
            newSession ()
            |> GameSession.flagCell first
            |> GameSession.canUndo
            |> Expect.isTrue "Flagging creates history")

        testCase "undoing a new game returns no session" (fun _ ->
            newSession ()
            |> GameSession.undo
            |> Expect.equal "There is nothing to undo" None)

        testCase "undoing a first reveal restores the unplaced board" (fun _ ->
            let initial = newSession ()
            initial
            |> reveal first
            |> GameSession.undo
            |> Expect.equal "Undo restores the original board" (Some initial))

        testCase "a first reveal after undo is safe" (fun _ ->
            newSession ()
            |> reveal first
            |> GameSession.undo
            |> Expect.wantSome "Expected undo to succeed"
            |> reveal second
            |> fun session -> Board.cellAt second session.Board
            |> Expect.equal "A different first reveal is safe" (Revealed 1))

        testCase "revealing a flag does not add history" (fun _ ->
            let flagged =
                newSession ()
                |> GameSession.flagCell first
            reveal first flagged
            |> Expect.equal "Flagged cells and history are unchanged" flagged)

        testCase "revealing a revealed cell does not add history" (fun _ ->
            let revealed =
                newSession ()
                |> reveal first
            reveal first revealed
            |> Expect.equal "Revealing again changes nothing" revealed)

        testCase "flagging a revealed cell does not add history" (fun _ ->
            let revealed =
                newSession ()
                |> reveal first
            GameSession.flagCell first revealed
            |> Expect.equal "A revealed cell cannot be flagged" revealed)
    ]
