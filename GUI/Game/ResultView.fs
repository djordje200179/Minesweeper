module Minesweeper.GUI.Game.ResultView

open Avalonia.Controls
open Avalonia.FuncUI.DSL
open Avalonia.Layout
open Avalonia.Media
open Minesweeper.GUI
open Minesweeper.GUI.Game.State

let private resultColor = function
    | Won -> Colors.success
    | Lost _ -> Colors.error
    | Playing -> Colors.text

let private resultTitle = function
    | Won -> "Board cleared!"
    | Lost _ -> "Game over"
    | Playing -> ""

let private resultMessage = function
    | Won -> "You found all the safe cells."
    | Lost location -> $"You hit a mine at row {location.Y}, column {location.X}."
    | Playing -> ""

let create outcome newGame dismiss =
    Border.create [
        Border.background Colors.overlay
        Border.child (
            Border.create [
                Border.width 300.0
                Border.padding 24
                Border.horizontalAlignment HorizontalAlignment.Center
                Border.verticalAlignment VerticalAlignment.Center
                Border.background Colors.surface
                Border.borderBrush Colors.strongBorder
                Border.borderThickness 1
                Border.cornerRadius 16
                Border.child (
                    StackPanel.create [
                        StackPanel.spacing 16.0
                        StackPanel.children [
                            TextBlock.create [
                                TextBlock.fontSize 24.0
                                TextBlock.fontWeight FontWeight.Bold
                                TextBlock.horizontalAlignment HorizontalAlignment.Center
                                TextBlock.foreground (resultColor outcome)
                                TextBlock.text (resultTitle outcome)
                            ]
                            TextBlock.create [
                                TextBlock.horizontalAlignment HorizontalAlignment.Center
                                TextBlock.textAlignment TextAlignment.Center
                                TextBlock.textWrapping TextWrapping.Wrap
                                TextBlock.foreground Colors.dialogText
                                TextBlock.text (resultMessage outcome)
                            ]
                            Button.create [
                                Button.horizontalAlignment HorizontalAlignment.Center
                                Button.horizontalContentAlignment HorizontalAlignment.Center
                                Button.width 150.0
                                Button.background Colors.accent
                                Button.foreground Colors.accentText
                                Button.content "New game"
                                Button.onClick (ignore >> newGame)
                            ]
                            Button.create [
                                Button.horizontalAlignment HorizontalAlignment.Center
                                Button.content "View board"
                                Button.onClick (ignore >> dismiss)
                            ]
                        ]
                    ]
                )
            ]
        )
    ]
