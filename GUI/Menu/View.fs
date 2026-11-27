module Minesweeper.GUI.Menu.View

open Avalonia.Controls
open Avalonia.FuncUI.DSL
open Avalonia.Layout
open Avalonia.Media
open Minesweeper.GUI
open Minesweeper.Level

let create onLevelSelected : Avalonia.FuncUI.Types.IView =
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
                TextBlock.text "Choose a level to start playing."
            ]
            StackPanel.create [
                StackPanel.orientation Orientation.Horizontal
                StackPanel.horizontalAlignment HorizontalAlignment.Center
                StackPanel.spacing 8.0
                StackPanel.children [
                    for level in Level.all do
                        Button.create [
                            Button.content level.Name
                            Button.background Colors.accent
                            Button.foreground Colors.accentText
                            Button.onClick (fun _ -> onLevelSelected level)
                        ]
                ]
            ]
        ]
    ]
