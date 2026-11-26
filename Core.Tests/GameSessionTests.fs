module Minesweeper.Core.Tests.GameSessionTests

open Expecto
open Minesweeper.GameSession
open Minesweeper.State
open Minesweeper.Utils

let private createBoard dimensions mineCount =
    Board.create dimensions mineCount
    |> Flip.Expect.wantOk "Expected a valid board"

let private reveal location session =
    GameSession.revealCell location session
    |> Flip.Expect.wantOk "Expected a safe reveal"

let private first = { Y = 0; X = 0 }
let private second = { Y = 0; X = 1 }
let private dimensions = { Height = 1; Width = 2 }

let private newSession () = createBoard dimensions 1 |> GameSession.create

[<Tests>]
let tests =
    testList "GameSession" [
        testCase "flagging places a flag" (fun _ ->
            let flagged = newSession () |> GameSession.flagCell first
            Expect.equal (Board.cellAt first flagged.Board) Flagged "Flag is placed")

        testCase "flagging a flagged cell removes the flag" (fun _ ->
            let unflagged = newSession () |> GameSession.flagCell first |> GameSession.flagCell first
            Expect.equal (Board.cellAt first unflagged.Board) Hidden "Flag is removed")

        testCase "undoing an unflag restores the flag" (fun _ ->
            let flagged = newSession () |> GameSession.flagCell first
            let unflagged = GameSession.flagCell first flagged
            Expect.equal (GameSession.undo unflagged) (Some flagged) "Undo restores the flag")

        testCase "undoing a flag restores the original board" (fun _ ->
            let initial = newSession ()
            let flagged = GameSession.flagCell first initial
            Expect.equal (GameSession.undo flagged) (Some initial) "Undo restores the original board")

        testCase "a new game cannot be undone" (fun _ ->
            Expect.isFalse (newSession () |> GameSession.canUndo) "A new game has no history")

        testCase "flagging enables undo" (fun _ ->
            let flagged = newSession () |> GameSession.flagCell first
            Expect.isTrue (GameSession.canUndo flagged) "Flagging creates history")

        testCase "undoing a new game returns no session" (fun _ ->
            Expect.equal (newSession () |> GameSession.undo) None "There is nothing to undo")

        testCase "undoing a first reveal restores the unplaced board" (fun _ ->
            let initial = newSession ()
            let revealed = reveal first initial
            Expect.equal (GameSession.undo revealed) (Some initial) "Undo restores the original board")

        testCase "a first reveal after undo is safe" (fun _ ->
            let revealed = newSession () |> reveal first
            let restored = GameSession.undo revealed |> Flip.Expect.wantSome "Expected undo to succeed"
            let revealedElsewhere = reveal second restored
            Expect.equal (Board.cellAt second revealedElsewhere.Board) (Revealed 1) "A different first reveal is safe")

        testCase "revealing a flag does not add history" (fun _ ->
            let flagged = newSession () |> GameSession.flagCell first
            let result = reveal first flagged
            Expect.equal result flagged "Flagged cells and history are unchanged")

        testCase "revealing a revealed cell does not add history" (fun _ ->
            let revealed = newSession () |> reveal first
            Expect.equal (reveal first revealed) revealed "Revealing again changes nothing")

        testCase "flagging a revealed cell does not add history" (fun _ ->
            let revealed = newSession () |> reveal first
            Expect.equal (GameSession.flagCell first revealed) revealed "A revealed cell cannot be flagged")
    ]
