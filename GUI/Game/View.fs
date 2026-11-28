module Minesweeper.GUI.Game.View

open Avalonia
open Avalonia.Controls
open Avalonia.FuncUI
open Avalonia.FuncUI.DSL
open Avalonia.Input
open Avalonia.Layout
open Avalonia.Controls.Primitives
open Avalonia.Media
open FsToolkit.ErrorHandling
open Minesweeper.GUI
open Minesweeper.GUI.Game.State
open Minesweeper.Board
open Minesweeper.Geometry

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

let private cellView board isPlaying revealCell flagCell location : Avalonia.FuncUI.Types.IView =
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
        Button.isEnabled (isPlaying && (cell.IsHidden || cell.IsFlagged))
    ]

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

                                board
                                |> Board.countAvailableFlags
                                |> string
                                |> TextBlock.text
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
                UniformGrid.children (
                    dimensions
                    |> Dimensions.locations
                    |> Seq.map (cellView board isPlaying revealCell flagCell)
                    |> Seq.toList
                )
            ]
        )
    ]

let private controlsView newGame changeLevel =
    StackPanel.create [
        Grid.row 4
        StackPanel.orientation Orientation.Horizontal
        StackPanel.horizontalAlignment HorizontalAlignment.Center
        StackPanel.spacing 8.0
        StackPanel.children [
            Button.create [
                Button.width 150.0
                Button.height 42.0
                Button.background Colors.accent
                Button.foreground Colors.accentText
                Button.borderThickness 0
                Button.fontSize 15.0
                Button.fontWeight FontWeight.SemiBold
                Button.content "New game"
                Button.onClick (ignore >> newGame)
            ]
            Button.create [
                Button.height 42.0
                Button.background Colors.surface
                Button.foreground Colors.text
                Button.content "Change level"
                Button.onClick (ignore >> changeLevel)
            ]
        ]
    ]

let private gameView current revealCell flagCell newGame changeLevel =
    let board = current.Board
    let isPlaying = current.Outcome.IsPlaying

    Grid.create [
        Grid.rowDefinitions "Auto,Auto,*,Auto,Auto"
        Grid.rowSpacing 8.0
        Grid.children [
            headerView board
            TextBlock.create [
                Grid.row 1
                TextBlock.foreground Colors.textMuted
                TextBlock.horizontalAlignment HorizontalAlignment.Center
                TextBlock.text $"Level: {current.Level.Name}"
            ]
            ScrollViewer.create [
                Grid.row 2
                ScrollViewer.horizontalAlignment HorizontalAlignment.Center
                ScrollViewer.verticalAlignment VerticalAlignment.Center
                ScrollViewer.horizontalScrollBarVisibility ScrollBarVisibility.Auto
                ScrollViewer.verticalScrollBarVisibility ScrollBarVisibility.Auto
                ScrollViewer.content (boardView board isPlaying revealCell flagCell)
            ]
            TextBlock.create [
                Grid.row 3
                TextBlock.fontSize 13.0
                TextBlock.foreground Colors.textMuted
                TextBlock.horizontalAlignment HorizontalAlignment.Center
                TextBlock.text "Left click to reveal  ·  Right click to flag"
            ]
            controlsView newGame changeLevel
        ]
    ]

let createMainView () =
    Component(fun ctx ->
        let game = ctx.useState None
        let resultDismissed = ctx.useState false

        let updateBoard current board =
            let outcome = if Board.isCleared board then Won else Playing
            game.Set (Some { current with Board = board; Outcome = outcome })

        let revealCell location =
            game.Current
            |> Option.iter (fun current ->
                current.Board
                |> Board.revealCell location
                |> Result.either
                    (updateBoard current)
                    (fun (MineHit hit) ->
                        game.Set (Some { current with Outcome = Lost hit })))

        let flagCell location =
            game.Current
            |> Option.iter (fun current ->
                current.Board
                |> Board.flagCell location
                |> updateBoard current)

        let newGame () =
            game.Current
            |> Option.iter (fun current ->
                resultDismissed.Set false
                game.Set (Some (createGame current.Level)))

        let selectLevel level =
            resultDismissed.Set false
            game.Set (Some (createGame level))

        let changeLevel () =
            resultDismissed.Set false
            game.Set None

        let screen : Avalonia.FuncUI.Types.IView =
            match game.Current with
            | None ->
                Border.create [
                    Border.verticalAlignment VerticalAlignment.Center
                    Border.child (Minesweeper.GUI.Menu.View.create selectLevel)
                ]
            | Some current ->
                gameView current revealCell flagCell newGame changeLevel

        Grid.create [
            Grid.children [
                Border.create [
                    Border.background Colors.background
                    Border.padding 24
                    Border.child screen
                ]
                match game.Current with
                | Some current when not current.Outcome.IsPlaying && not resultDismissed.Current ->
                    ResultView.create current.Outcome newGame (fun () -> resultDismissed.Set true)
                | _ -> ()
            ]
        ]
    )

