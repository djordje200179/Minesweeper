module Minesweeper.GUI.Menu.View

open Avalonia.Automation
open Avalonia.Controls
open Avalonia.FuncUI.Builder
open Avalonia.FuncUI.DSL
open Avalonia.Layout
open Avalonia.Media
open Minesweeper.GUI
open Minesweeper.Level

let create onLevelSelected : Avalonia.FuncUI.Types.IView =
    StackPanel.create [
        StackPanel.horizontalAlignment HorizontalAlignment.Stretch
        StackPanel.verticalAlignment VerticalAlignment.Center
        StackPanel.maxWidth 360.0
        StackPanel.spacing 16.0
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
                TextBlock.textAlignment TextAlignment.Center
                TextBlock.textWrapping TextWrapping.Wrap
                TextBlock.text "Choose a level to start playing."
            ]
            StackPanel.create [
                StackPanel.spacing 8.0
                StackPanel.children [
                    for level in Level.all do
                        let details = $"{level.Dimensions.Width} x {level.Dimensions.Height} · {level.MinesCount} mines"

                        Button.create [
                            Button.horizontalAlignment HorizontalAlignment.Stretch
                            Button.horizontalContentAlignment HorizontalAlignment.Stretch
                            Button.padding (16.0, 12.0)
                            Button.background Colors.surface
                            Button.borderBrush Colors.surfaceBorder
                            Button.borderThickness 1
                            Button.cornerRadius 10
                            AttrBuilder<Button>.CreateProperty(
                                AutomationProperties.NameProperty, $"{level.Name}, {details}", ValueNone)
                            Button.content (
                                Grid.create [
                                    Grid.columnDefinitions "*,Auto"
                                    Grid.children [
                                        StackPanel.create [
                                            StackPanel.spacing 3.0
                                            StackPanel.children [
                                                TextBlock.create [
                                                    TextBlock.fontWeight FontWeight.SemiBold
                                                    TextBlock.foreground Colors.text
                                                    TextBlock.text level.Name
                                                ]
                                                TextBlock.create [
                                                    TextBlock.fontSize 12.0
                                                    TextBlock.foreground Colors.textMuted
                                                    TextBlock.text details
                                                ]
                                            ]
                                        ]
                                        TextBlock.create [
                                            Grid.column 1
                                            TextBlock.verticalAlignment VerticalAlignment.Center
                                            TextBlock.foreground Colors.textMuted
                                            TextBlock.text "Play"
                                        ]
                                    ]
                                ]
                            )
                            Button.onClick (fun _ -> onLevelSelected level)
                        ]
                ]
            ]
        ]
    ]
