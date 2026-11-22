module Minesweeper.GUI.Game.View

open Avalonia
open Avalonia.Controls
open Avalonia.FuncUI
open Avalonia.FuncUI.DSL
open Avalonia.Input
open Avalonia.Layout
open Avalonia.Controls.Primitives
open Avalonia.Media
open Minesweeper.GUI
open Minesweeper.GUI.Game.State
open Minesweeper.State
open Minesweeper.Utils

module private GameColors =
    let boardBackground = "#121D2D"
    let tileHidden = "#334155"
    let tileFlagged = "#F59E0B"
    let tileRevealed = "#1E293B"
    let flagText = "#111827"
    let textHidden = "#E2E8F0"
    let numberOne = "#38BDF8"
    let numberTwo = "#34D399"
    let numberThree = "#FB7185"
    let numberOther = "#C4B5FD"

let private cellText = function
    | Hidden -> ""
    | Flagged -> "⚑"
    | Revealed 0 -> " "
    | Revealed count -> string count

let private cellBackground = function
    | Hidden -> GameColors.tileHidden
    | Flagged -> GameColors.tileFlagged
    | Revealed _ -> GameColors.tileRevealed

let private cellForeground = function
    | Flagged -> GameColors.flagText
    | Revealed 1 -> GameColors.numberOne
    | Revealed 2 -> GameColors.numberTwo
    | Revealed 3 -> GameColors.numberThree
    | Revealed _ -> GameColors.numberOther
    | Hidden -> GameColors.textHidden

let private headerView board =
    StackPanel.create [
        StackPanel.horizontalAlignment HorizontalAlignment.Center
        StackPanel.spacing 14.0
        StackPanel.children [
            TextBlock.create [
                TextBlock.fontSize 30.0
                TextBlock.fontWeight FontWeight.Bold
                TextBlock.foreground Colors.text
                TextBlock.horizontalAlignment HorizontalAlignment.Center
                TextBlock.text "Minesweeper"
            ]
            TextBlock.create [
                TextBlock.fontSize 14.0
                TextBlock.foreground Colors.textMuted
                TextBlock.horizontalAlignment HorizontalAlignment.Center
                TextBlock.text "A little logic, one careful click at a time."
            ]
            Border.create [
                Border.background Colors.surface
                Border.borderBrush Colors.surfaceBorder
                Border.borderThickness 1
                Border.cornerRadius 10
                Border.padding (14.0, 8.0)
                Border.horizontalAlignment HorizontalAlignment.Center
                Border.child (
                    StackPanel.create [
                        StackPanel.orientation Orientation.Vertical
                        StackPanel.horizontalAlignment HorizontalAlignment.Center
                        StackPanel.children [
                            TextBlock.create [
                                TextBlock.fontSize 11.0
                                TextBlock.foreground Colors.textMuted
                                TextBlock.text "MINES LEFT"
                            ]
                            TextBlock.create [
                                TextBlock.fontSize 22.0
                                TextBlock.fontWeight FontWeight.Bold
                                TextBlock.foreground Colors.text
                                TextBlock.horizontalAlignment HorizontalAlignment.Center
                                TextBlock.text (string (Board.countAvailableFlags board))
                            ]
                        ]
                    ]
                )
            ]
        ]
    ]

let private boardView board isPlaying revealCell flagCell =
    let dimensions = Board.dimensions board

    Border.create [
        Border.background GameColors.boardBackground
        Border.borderBrush Colors.surfaceBorder
        Border.borderThickness 1
        Border.cornerRadius 16
        Border.padding 14
        Border.child (
            UniformGrid.create [
                UniformGrid.columns dimensions.Width
                UniformGrid.rows dimensions.Height
                UniformGrid.columnSpacing 4.0
                UniformGrid.rowSpacing 4.0
                UniformGrid.children [
                    for y in 0 .. dimensions.Height - 1 do
                        for x in 0 .. dimensions.Width - 1 do
                            let location = { Y = y; X = x }
                            let cell = Board.cellAt location board
                            Button.create [
                                Button.width 38.0
                                Button.height 38.0
                                Button.padding 0
                                Button.background (cellBackground cell)
                                Button.borderBrush Colors.strongBorder
                                Button.borderThickness 1
                                Button.foreground (cellForeground cell)
                                Button.fontSize 17.0
                                Button.fontWeight FontWeight.Bold
                                Button.horizontalContentAlignment HorizontalAlignment.Center
                                Button.verticalContentAlignment VerticalAlignment.Center
                                Button.content (cellText cell)
                                Button.onClick (fun _ -> revealCell location)
                                Button.onPointerPressed (fun e ->
                                    if e.Properties.PointerUpdateKind = PointerUpdateKind.RightButtonPressed then
                                        e.Handled <- true
                                        flagCell location)
                                Button.isEnabled (
                                    isPlaying &&
                                    match cell with
                                    | Hidden
                                    | Flagged -> true
                                    | Revealed _ -> false
                                )
                            ]
                ]
            ]
        )
    ]

let createMainView () =
    Component(fun ctx ->
        let game = ctx.useState (createGame ())
        let resultDismissed = ctx.useState false

        let newGame () =
            resultDismissed.Set false
            game.Set (createGame ())

        let revealCell location =
            let current = game.Current
            match current.Outcome, Board.cellAt location current.Board with
            | Playing, Hidden ->
                match Board.revealCell location current.Board with
                | Ok board ->
                    let outcome = if Board.isCleared board then Won else Playing
                    game.Set { current with Board = board; Outcome = outcome }
                | Error (MineHit hit) ->
                    game.Set { current with Outcome = Lost hit }
            | _ -> ()

        let flagCell location =
            let current = game.Current
            match current.Outcome, Board.cellAt location current.Board with
            | Playing, (Hidden | Flagged) ->
                let board = Board.flagCell location current.Board
                let outcome = if Board.isCleared board then Won else Playing
                game.Set { current with Board = board; Outcome = outcome }
            | _ -> ()

        let isPlaying = game.Current.Outcome = Playing

        Grid.create [
            Grid.children [
                Border.create [
                    Border.background Colors.background
                    Border.padding 24
                    Border.child (
                        StackPanel.create [
                            StackPanel.orientation Orientation.Vertical
                            StackPanel.horizontalAlignment HorizontalAlignment.Center
                            StackPanel.verticalAlignment VerticalAlignment.Center
                            StackPanel.spacing 14.0
                            StackPanel.children [
                                    headerView game.Current.Board
                                    boardView game.Current.Board isPlaying revealCell flagCell
                                    TextBlock.create [
                                        TextBlock.fontSize 13.0
                                        TextBlock.foreground Colors.textMuted
                                        TextBlock.horizontalAlignment HorizontalAlignment.Center
                                        TextBlock.text "Left click to reveal  ·  Right click to flag"
                                    ]
                                    Button.create [
                                        Button.width 150.0
                                        Button.height 42.0
                                        Button.horizontalAlignment HorizontalAlignment.Center
                                        Button.background Colors.accent
                                        Button.foreground Colors.accentText
                                        Button.borderThickness 0
                                        Button.fontSize 15.0
                                        Button.fontWeight FontWeight.SemiBold
                                        Button.horizontalContentAlignment HorizontalAlignment.Center
                                        Button.verticalContentAlignment VerticalAlignment.Center
                                        Button.content "New game"
                                        Button.onClick (fun _ -> newGame ())
                                    ]
                            ]
                        ]
                    )
                ]
                if not isPlaying && not resultDismissed.Current then
                    ResultView.create game.Current.Outcome newGame (fun () -> resultDismissed.Set true)
            ]
        ]
    )

