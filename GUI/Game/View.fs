module Minesweeper.GUI.Game.View

open Avalonia
open Avalonia.Automation
open Avalonia.Controls
open Avalonia.FuncUI
open Avalonia.FuncUI.Builder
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

let private cellLabel location cell =
    let state =
        match cell with
        | Hidden -> "hidden"
        | Flagged -> "flagged"
        | Revealed 1 -> "revealed, 1 neighboring mine"
        | Revealed count -> $"revealed, {count} neighboring mines"

    $"Row {location.Y}, column {location.X}: {state}"

let private cellView board isPlaying revealCell flagCell location : Avalonia.FuncUI.Types.IView =
    let cell = Board.cellAt location board
    let label = cellLabel location cell

    if isPlaying && (cell.IsHidden || cell.IsFlagged) then
        Button.create [
            Button.width 38.0
            Button.height 38.0
            Button.padding 0
            Button.background (cellBackground cell)
            Button.borderBrush Colors.strongBorder
            Button.borderThickness 1
            Button.cornerRadius 5
            Button.foreground (cellForeground cell)
            Button.fontSize 17.0
            Button.fontWeight FontWeight.Bold
            Button.horizontalContentAlignment HorizontalAlignment.Center
            Button.verticalContentAlignment VerticalAlignment.Center
            AttrBuilder<Button>.CreateProperty(AutomationProperties.NameProperty, label, ValueNone)
            Button.content (cellText cell)
            Button.onClick (fun _ -> revealCell location)
            Button.onPointerPressed (fun e ->
                if e.Properties.PointerUpdateKind = PointerUpdateKind.RightButtonPressed then
                    e.Handled <- true
                    flagCell location)
            Button.onKeyDown (fun e ->
                if e.Key = Key.F then
                    e.Handled <- true
                    flagCell location)
        ]
    else
        ViewBuilder.Create<Label> [
            Label.width 38.0
            Label.height 38.0
            Label.padding 0
            Label.background (cellBackground cell)
            Label.borderBrush Colors.surfaceBorder
            Label.borderThickness 1
            Label.cornerRadius 5
            Label.horizontalContentAlignment HorizontalAlignment.Center
            Label.verticalContentAlignment VerticalAlignment.Center
            AttrBuilder<Label>.CreateProperty(AutomationProperties.NameProperty, label, ValueNone)
            Label.content (
                TextBlock.create [
                    TextBlock.foreground (cellForeground cell)
                    TextBlock.fontSize 17.0
                    TextBlock.fontWeight FontWeight.Bold
                    TextBlock.text (cellText cell)
                ]
            )
        ]

let private headerView board levelName =
    StackPanel.create [
        StackPanel.horizontalAlignment HorizontalAlignment.Center
        StackPanel.spacing 10.0
        StackPanel.children [
            TextBlock.create [
                TextBlock.fontSize 30.0
                TextBlock.fontWeight FontWeight.Bold
                TextBlock.foreground Colors.text
                TextBlock.horizontalAlignment HorizontalAlignment.Center
                TextBlock.text "Minesweeper"
            ]
            Border.create [
                Border.width 260.0
                Border.background Colors.surface
                Border.borderBrush Colors.surfaceBorder
                Border.borderThickness 1
                Border.cornerRadius 10
                Border.padding (16.0, 8.0)
                Border.horizontalAlignment HorizontalAlignment.Center
                Border.child (
                    Grid.create [
                        Grid.columnDefinitions "*,*"
                        Grid.children [
                            StackPanel.create [
                                StackPanel.horizontalAlignment HorizontalAlignment.Center
                                StackPanel.children [
                                    TextBlock.create [
                                        TextBlock.fontSize 11.0
                                        TextBlock.foreground Colors.textMuted
                                        TextBlock.horizontalAlignment HorizontalAlignment.Center
                                        TextBlock.text "LEVEL"
                                    ]
                                    TextBlock.create [
                                        TextBlock.fontSize 18.0
                                        TextBlock.fontWeight FontWeight.Bold
                                        TextBlock.foreground Colors.text
                                        TextBlock.horizontalAlignment HorizontalAlignment.Center
                                        TextBlock.text levelName
                                    ]
                                ]
                            ]
                            StackPanel.create [
                                Grid.column 1
                                StackPanel.horizontalAlignment HorizontalAlignment.Center
                                StackPanel.children [
                                    TextBlock.create [
                                        TextBlock.fontSize 11.0
                                        TextBlock.foreground Colors.textMuted
                                        TextBlock.horizontalAlignment HorizontalAlignment.Center
                                        TextBlock.text "MINES LEFT"
                                    ]
                                    TextBlock.create [
                                        TextBlock.fontSize 18.0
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
        Grid.row 3
        StackPanel.orientation Orientation.Horizontal
        StackPanel.horizontalAlignment HorizontalAlignment.Center
        StackPanel.spacing 8.0
        StackPanel.children [
            Button.create [
                Button.width 124.0
                Button.height 42.0
                Button.horizontalContentAlignment HorizontalAlignment.Center
                Button.background Colors.accent
                Button.foreground Colors.accentText
                Button.borderThickness 0
                Button.cornerRadius 8
                Button.fontSize 15.0
                Button.fontWeight FontWeight.SemiBold
                Button.content "New game"
                Button.onClick (ignore >> newGame)
            ]
            Button.create [
                Button.width 124.0
                Button.height 42.0
                Button.horizontalContentAlignment HorizontalAlignment.Center
                Button.background Colors.surface
                Button.borderBrush Colors.surfaceBorder
                Button.borderThickness 1
                Button.cornerRadius 8
                Button.foreground Colors.text
                Button.fontSize 15.0
                Button.fontWeight FontWeight.SemiBold
                Button.content "Change level"
                Button.onClick (ignore >> changeLevel)
            ]
        ]
    ]

let private gameView current revealCell flagCell newGame changeLevel =
    let board = current.Board
    let isPlaying = current.Outcome.IsPlaying
    let status, statusColor =
        match current.Outcome with
        | Playing -> "Reveal: click or Enter  ·  Flag: right click or F", Colors.textMuted
        | Won -> "Board cleared!", Colors.success
        | Lost _ -> "Game over", Colors.error

    Grid.create [
        Grid.rowDefinitions "Auto,*,Auto,Auto"
        Grid.rowSpacing 8.0
        Grid.children [
            headerView board current.Level.Name
            ScrollViewer.create [
                Grid.row 1
                ScrollViewer.horizontalAlignment HorizontalAlignment.Center
                ScrollViewer.verticalAlignment VerticalAlignment.Center
                ScrollViewer.horizontalScrollBarVisibility ScrollBarVisibility.Auto
                ScrollViewer.verticalScrollBarVisibility ScrollBarVisibility.Auto
                ScrollViewer.content (boardView board isPlaying revealCell flagCell)
            ]
            TextBlock.create [
                Grid.row 2
                TextBlock.fontSize 13.0
                TextBlock.foreground statusColor
                TextBlock.horizontalAlignment HorizontalAlignment.Center
                TextBlock.textAlignment TextAlignment.Center
                TextBlock.textWrapping TextWrapping.Wrap
                TextBlock.text status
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

        let selectLevel level =
            resultDismissed.Set false
            game.Set (Some (createGame level))

        let newGame () =
            game.Current
            |> Option.iter (_.Level >> selectLevel)

        let changeLevel () =
            resultDismissed.Set false
            game.Set None

        let screen : Avalonia.FuncUI.Types.IView =
            match game.Current with
            | None ->
                ScrollViewer.create [
                    ScrollViewer.horizontalScrollBarVisibility ScrollBarVisibility.Disabled
                    ScrollViewer.verticalScrollBarVisibility ScrollBarVisibility.Auto
                    ScrollViewer.content (Minesweeper.GUI.Menu.View.create selectLevel)
                ]
            | Some current ->
                gameView current revealCell flagCell newGame changeLevel

        let result =
            game.Current
            |> Option.filter (fun current -> not current.Outcome.IsPlaying && not resultDismissed.Current)

        Grid.create [
            Grid.children [
                Border.create [
                    Border.background Colors.background
                    Border.padding 24
                    Border.isEnabled (Option.isNone result)
                    Border.child screen
                ]
                match result with
                | Some current ->
                    ResultView.create current.Outcome newGame (fun () -> resultDismissed.Set true)
                | None -> ()
            ]
        ]
    )

