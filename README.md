# Minesweeper

An F# Minesweeper game with command-line and graphical interfaces.

## Requirements

- .NET 11 SDK

Run the following commands from the repository root.

## Play

Command-line interface:

```shell
dotnet run --project CLI
```

Choose `r` to reveal or `f` to flag/unflag, then enter the row and column as `y x`. Coordinates start at zero.

Graphical interface:

```shell
dotnet run --project GUI
```

Left-click to reveal and right-click to flag/unflag. The first reveal is safe in both interfaces.

## Build and test

```shell
dotnet build Minesweeper.sln
dotnet test Core.Tests
```

`Core` contains the game rules; `Core.Tests` contains their tests.
